# t03_io_lib.R -- reading the certified inputs and writing T3's outputs. Hex addresses are read as text everywhere (trap 51).
open_duck <- function() {
  con <- dbConnect(duckdb::duckdb())
  if (nzchar(Sys.getenv("DUCK_TMP"))) { dir.create(Sys.getenv("DUCK_TMP"), recursive = TRUE, showWarnings = FALSE); dbExecute(con, sprintf("PRAGMA temp_directory='%s'", Sys.getenv("DUCK_TMP"))) }
  if (nzchar(Sys.getenv("DUCK_MEM"))) dbExecute(con, sprintf("PRAGMA memory_limit='%s'", Sys.getenv("DUCK_MEM")))
  dbExecute(con, sprintf("PRAGMA threads=%d", as.integer(Sys.getenv("DUCK_THREADS", "2"))))    # trap 47: the pool is otherwise sized to the node
  dbExecute(con, "PRAGMA preserve_insertion_order=false")
  con
}
read_stock <- function(path) {
  x <- utils::read.csv(path, stringsAsFactors = FALSE, colClasses = c(wallet = "character", symbol = "character"))
  if (!"init_used_adopted" %in% names(x)) x$init_used_adopted <- x$init_used         # a plain collect's file (test fixtures)
  x$wallet <- tolower(x$wallet)
  if (!all(grepl("^0x[0-9a-f]{40}$", x$wallet))) stop("the stock file has a malformed address")
  x <- x[x$init_used_adopted > 0, c("wallet", "symbol", "init_used_adopted")]
  names(x)[3] <- "stock"; x
}
read_roles <- function(path) {
  x <- utils::read.csv(path, stringsAsFactors = FALSE, colClasses = "character", encoding = "UTF-8")
  x$wallet <- tolower(x$wallet)
  if (anyDuplicated(x$wallet)) stop("the roles file lists a wallet twice")
  stats::setNames(x$memo_group, x$wallet)
}
role_of <- function(w, ROLE) { r <- unname(ROLE[w]); if (is.na(r)) "Unidentified" else r }

# wallets to chunks: greedy on blocks, largest first, ties by address. Deterministic given its two inputs.
chunk_map <- function(pair_sizes, INI, n_chunks) {
  P <- utils::read.csv(pair_sizes, stringsAsFactors = FALSE, colClasses = c(wallet = "character", symbol = "character"))
  a <- stats::aggregate(list(n = P$n_blocks), by = list(wallet = tolower(P$wallet)), FUN = sum)
  extra <- setdiff(unique(INI$wallet), a$wallet)
  if (length(extra)) a <- rbind(a, data.frame(wallet = extra, n = 0))
  a <- a[order(-a$n, a$wallet), ]
  load <- numeric(n_chunks); ch <- integer(nrow(a))
  for (i in seq_len(nrow(a))) { j <- which.min(load); ch[i] <- j; load[j] <- load[j] + a$n[i] + 1 }
  data.frame(wallet = a$wallet, n_blocks = a$n, chunk = ch, stringsAsFactors = FALSE)
}

# the collector's netting expressions: per transaction its in and out; per block their sums and what same-tx matching leaves on each side
copy_blocks <- function(con, path) {
  tmp <- paste0(path, ".tmp")
  dbExecute(con, sprintf("
  COPY (
    WITH tx AS (
      SELECT wallet, symbol, ts, tx_hash,
             SUM(CASE WHEN dir =  1 THEN amount ELSE 0 END) AS i,
             SUM(CASE WHEN dir = -1 THEN amount ELSE 0 END) AS o
      FROM ev WHERE ts >= TIMESTAMP '2020-01-01' AND wallet IN (SELECT wallet FROM chunk_wallets)
      GROUP BY 1, 2, 3, 4)
    SELECT wallet, symbol, epoch(ts) AS t, SUM(i) AS r, SUM(o) AS s, SUM(LEAST(i, o)) AS mtx,
           SUM(i - LEAST(i, o)) AS rrem, SUM(o - LEAST(i, o)) AS srem, COUNT(*) AS n_tx
    FROM tx GROUP BY 1, 2, 3
  ) TO '%s' (FORMAT PARQUET, COMPRESSION ZSTD)", tmp))
  file.rename(tmp, path)
}
# one row per pair: where its blocks sit in BK (start = 0: no in-window event), and its stock
union_pairs <- function(BK, INI, chunk_wallets) {
  k <- BK[, .(start = .I[1L], len = .N), by = .(wallet, symbol)]
  s <- as.data.table(INI)[wallet %in% chunk_wallets]
  x <- merge(k, s, by = c("wallet", "symbol"), all = TRUE)
  x[is.na(start), `:=`(start = 0L, len = 0L)]; x[is.na(stock), stock := 0]
  as.data.frame(x[order(wallet, symbol)])
}
pair_block <- function(BK, pairs, p) {
  if (pairs$start[p] == 0L) return(list(t = numeric(0), r = numeric(0), s = numeric(0), mtx = numeric(0), rrem = numeric(0), srem = numeric(0)))
  ix <- pairs$start[p]:(pairs$start[p] + pairs$len[p] - 1L)
  list(t = BK$t[ix], r = BK$r[ix], s = BK$s[ix], mtx = BK$mtx[ix], rrem = BK$rrem[ix], srem = BK$srem[ix])
}
# pieces in the collector's chunk schema, as far as aft_aggregate.R and the gates read it
write_pieces <- function(con, D, path, wend) {
  tmp <- paste0(path, ".tmp")
  duckdb_register(con, "pieces_df", as.data.frame(D), overwrite = TRUE)
  dbExecute(con, sprintf("
  COPY (
    SELECT wallet, symbol, amount,
           CASE WHEN in_t  IS NULL THEN NULL ELSE make_timestamp(CAST(in_t  AS BIGINT) * 1000000) END AS in_ts,
           (ini = 1) AS is_initial,
           CASE WHEN out_t IS NULL THEN NULL ELSE make_timestamp(CAST(out_t AS BIGINT) * 1000000) END AS out_ts,
           CASE cls WHEN 1 THEN 'matched' WHEN 2 THEN 'anomalous_negative' WHEN 3 THEN 'still_held' ELSE 'unfunded_outflow' END AS class,
           CASE WHEN in_t IS NOT NULL AND out_t IS NOT NULL THEN out_t - in_t END AS dwell_sec,
           CASE WHEN cls = 3 THEN %.0f - in_t END AS censored_sec,
           CAST(stx AS BOOLEAN) AS same_tx, CAST(sbl AS BOOLEAN) AS same_block
    FROM pieces_df
  ) TO '%s' (FORMAT PARQUET, COMPRESSION ZSTD)", wend, tmp))
  duckdb_unregister(con, "pieces_df")
  file.rename(tmp, path)
}
stock_only_acct <- function(stock) c(inflow = 0, outflow = 0, atomic = 0, same_tx = 0, exits = 0, still_held = 0, anomalous = 0, unfunded = 0,
  stock = stock, stock_matched = 0, stock_held = stock, n_lots = 0, n_events = 0, n_drains = 0, neg_bins = 0, gross = stock, lost = 0,
  gap_in = 0, gap_out = 0, gap_end = 0, gap_bins = 0, gap_pool = 0, gap_x = 0, n_checks = 0, expo_lhs = 0, expo_rhs = 0, expo_dated = 0, exact_done = 0)
# the proportional aggregates in aft_aggregate.R's schema; wallet-year summed over the wallet's pairs
write_prop <- function(con, EX, CE, WY, d, tag) {
  wr <- function(df, nm) { f <- file.path(d, sprintf("%s_%s.parquet", tag, nm))
    duckdb_register(con, "prop_df", as.data.frame(df), overwrite = TRUE)
    dbExecute(con, sprintf("COPY (SELECT * FROM prop_df) TO '%s' (FORMAT PARQUET, COMPRESSION ZSTD)", paste0(f, ".tmp")))
    duckdb_unregister(con, "prop_df"); file.rename(paste0(f, ".tmp"), f) }
  if (nrow(EX)) {
    wr(EX[, .(wallet, symbol, week, W, S1, S2, n)], "exit")
    wr(EX[, .(wallet, symbol, week, W, S1 = S1c, S2 = S2c, n)], "exitc")
  }
  if (nrow(CE)) wr(CE[, .(wallet, symbol, week, cbin, V, n)], "cens")
  if (nrow(WY)) { W <- WY[, lapply(.SD, sum), by = .(wallet, yr), .SDcols = setdiff(names(WY), c("wallet", "symbol", "yr"))]; wr(W, "wy") }
}
