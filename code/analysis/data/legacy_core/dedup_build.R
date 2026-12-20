#!/usr/bin/env Rscript
# ============================================================
# dedup_build.R -- note A, item 1: THE DEDUPLICATED ERC-20 EXTRACT. The raw extract is read, never written.
#
# Key (the network build's): block_number, transaction_hash, token_address, erc20_from, erc20_to, raw_value.
# One row per key, in the raw schema, plus `multiplicity` = how many raw rows merged into it. Where the
# merged rows differ in a column outside the key (the joined token and address-type columns), the kept row
# is the lexicographically smallest of those columns taken TOGETHER (min over one struct), so every kept row
# is a real row of the extract and the choice is the same on every run.
#
# Month by month (ym of block_timestamp). The file ranges are read first (timestamp column alone). If the files
# are time-ordered, each month reads only the files that overlap it. THE PRODUCTION EXPORT IS NOT (2026-10-05:
# every file spans a median 2,905 days, so a month would read all 1,990 files): then ONE pass writes a
# month-partitioned stage of the raw rows to STAGE_DIR (all columns), the stage must carry exactly the raw
# extract's rows month by month, and each month is deduplicated from its own partition. A month's file is
# written to a temporary name and renamed, so a resubmitted job skips finished months, and a finished stage
# (_STAGE_DONE) is reused. Every month must carry its raw row mass exactly: SUM(multiplicity) == its raw rows.
#
# Out: <OUT_DIR_E>/ym=YYYYMM/part.parquet, <OUT_DIR_E>/_MANIFEST.txt (per-file md5 and the set md5), and
# <OUT_DIR_R>/dedup_by_month.csv with the per-month diagnostics.
#   ETH_DIR OUT_DIR_E OUT_DIR_R [STAGE_DIR] [DUCK_TMP DUCK_MEM DUCK_THREADS] Rscript dedup_build.R
# (STAGE_DIR is required when the files are not time-ordered; it is removed by the launcher on success.)
# ============================================================
suppressMessages({ library(DBI); library(duckdb) })
e <- function(k) { v <- Sys.getenv(k); if (!nzchar(v)) stop(k, " is not set"); v }
ETH <- e("ETH_DIR"); OUTE <- e("OUT_DIR_E"); OUTR <- e("OUT_DIR_R")
dir.create(OUTE, recursive = TRUE, showWarnings = FALSE); dir.create(OUTR, recursive = TRUE, showWarnings = FALSE)
stamp <- function(m) cat(sprintf("[%s] %s\n", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), m))
md5 <- function(f) unname(tools::md5sum(f))
q <- function(s) gsub("'", "''", s)
con <- dbConnect(duckdb::duckdb()); on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)
if (nzchar(Sys.getenv("DUCK_TMP"))) dbExecute(con, sprintf("PRAGMA temp_directory='%s';", Sys.getenv("DUCK_TMP")))
if (nzchar(Sys.getenv("DUCK_MEM"))) dbExecute(con, sprintf("PRAGMA memory_limit='%s';", Sys.getenv("DUCK_MEM")))
if (nzchar(Sys.getenv("DUCK_THREADS"))) dbExecute(con, sprintf("PRAGMA threads=%d;", as.integer(Sys.getenv("DUCK_THREADS"))))
dbExecute(con, "PRAGMA preserve_insertion_order=false;")
RAW <- sort(Sys.glob(file.path(ETH, "erc20", "*.parquet")))
stamp(sprintf("raw extract: %d files", length(RAW)))
COLS <- c("block_timestamp", "block_number", "transaction_hash", "token_address", "symbol", "name", "decimals",
          "erc20_from", "erc20_to", "raw_value", "from_addr_type", "to_addr_type", "amount")
got <- dbGetQuery(con, sprintf("DESCRIBE SELECT * FROM read_parquet('%s')", q(RAW[1])))$column_name
if (!identical(got, COLS)) stop("the raw schema is not the one this script was written for: ", paste(got, collapse = ", "))

# ---- the files' time ranges ---------------------------------------------------------------------
FR <- file.path(OUTR, "raw_file_ranges.csv")
if (!file.exists(FR)) {
  stamp("reading every file's time range (timestamp column only) ...")
  fr <- dbGetQuery(con, sprintf("SELECT filename, MIN(block_timestamp) AS t0, MAX(block_timestamp) AS t1, COUNT(*) AS n
                                 FROM read_parquet('%s', filename = true) GROUP BY filename", q(file.path(ETH, "erc20", "*.parquet"))))
  utils::write.csv(fr, FR, row.names = FALSE)
}
fr <- utils::read.csv(FR, stringsAsFactors = FALSE)
fr$t0 <- as.POSIXct(fr$t0, tz = "UTC"); fr$t1 <- as.POSIXct(fr$t1, tz = "UTC")
span_days <- as.numeric(difftime(fr$t1, fr$t0, units = "days"))
stamp(sprintf("files span a median of %.1f days (max %.1f); raw rows %s", stats::median(span_days), max(span_days),
              format(sum(fr$n), big.mark = ",")))
STAGED <- stats::median(span_days) > 92
if (STAGED) {
  STG <- Sys.getenv("STAGE_DIR")
  if (!nzchar(STG)) stop("the raw files are not time-ordered (median span > 3 months) and STAGE_DIR is not set: ",
                         "this build would read every file for every month")
  MK <- file.path(STG, "_STAGE_DONE")
  if (!file.exists(MK)) {
    if (dir.exists(STG)) unlink(STG, recursive = TRUE); dir.create(STG, recursive = TRUE)
    # cap the partition buffers: 96 open partitions of wide rows must not outgrow the memory limit
    invisible(tryCatch(dbExecute(con, "SET partitioned_write_flush_threshold = 131072;"), error = function(e) NULL))
    stamp(sprintf("the files are not time-ordered: ONE pass into a month-partitioned stage at %s ...", STG))
    dbExecute(con, sprintf("COPY (SELECT *, CAST(strftime(block_timestamp, '%%Y%%m') AS INTEGER) AS ym FROM read_parquet('%s'))
      TO '%s' (FORMAT PARQUET, PARTITION_BY (ym), COMPRESSION ZSTD)", q(file.path(ETH, "erc20", "*.parquet")), q(STG)))
    # the stage must carry every raw row, month by month (the months as the timestamps give them)
    sc <- dbGetQuery(con, sprintf("SELECT ym, COUNT(*) AS n FROM read_parquet('%s', hive_partitioning = true) GROUP BY ym ORDER BY ym",
                                  q(file.path(STG, "ym=*", "*.parquet"))))
    if (!isTRUE(sum(as.numeric(sc$n)) == sum(as.numeric(fr$n))))
      stop(sprintf("the stage holds %s rows, the raw extract %s -- not staged completely", sum(as.numeric(sc$n)), sum(as.numeric(fr$n))))
    utils::write.csv(sc, file.path(OUTR, "stage_rows_by_month.csv"), row.names = FALSE)
    writeLines("done", MK)
    stamp(sprintf("stage written: %d month partitions, %s rows (= the raw extract)", nrow(sc), format(sum(as.numeric(sc$n)), big.mark = ",")))
  } else stamp(sprintf("stage exists at %s -- reusing it", STG))
}

months <- seq(as.Date(format(min(fr$t0), "%Y-%m-01")), as.Date(format(max(fr$t1), "%Y-%m-01")), by = "month")
DIAG <- file.path(OUTR, "dedup_by_month.csv")
D <- if (file.exists(DIAG)) utils::read.csv(DIAG) else NULL
for (i in seq_along(months)) {
  m0 <- months[i]; m1 <- seq(m0, by = "month", length.out = 2)[2]
  ym <- as.integer(format(m0, "%Y%m"))
  dst <- file.path(OUTE, sprintf("ym=%d", ym), "part.parquet")
  if (file.exists(dst) && !is.null(D) && ym %in% D$ym) { stamp(sprintf("ym %d already built -- skipping", ym)); next }
  t0 <- as.POSIXct(paste(m0, "00:00:00"), tz = "UTC"); t1 <- as.POSIXct(paste(m1, "00:00:00"), tz = "UTC")
  if (STAGED) {
    pd <- file.path(STG, sprintf("ym=%d", ym))
    if (!dir.exists(pd)) next
    fs <- sort(Sys.glob(file.path(pd, "*.parquet")))
    # the stage's own `ym` column is dropped by naming the raw columns: the output keeps the raw schema
    src <- sprintf("(SELECT %s FROM read_parquet('%s', hive_partitioning = false))", paste(COLS, collapse = ", "),
                   q(file.path(pd, "*.parquet")))
  } else {
    fs <- fr$filename[fr$t1 >= t0 & fr$t0 < t1]
    if (!length(fs)) next
    src <- sprintf("read_parquet([%s])", paste(sprintf("'%s'", q(fs)), collapse = ", "))
  }
  win <- sprintf("block_timestamp >= TIMESTAMP '%s' AND block_timestamp < TIMESTAMP '%s'", format(m0), format(m1))
  dbExecute(con, sprintf("CREATE OR REPLACE TEMP TABLE g AS
    SELECT block_number, transaction_hash, token_address, erc20_from, erc20_to, raw_value,
           min(struct_pack(block_timestamp := block_timestamp, symbol := symbol, name := name, decimals := decimals,
                           from_addr_type := from_addr_type, to_addr_type := to_addr_type, amount := amount)) AS r,
           COUNT(*) AS multiplicity,
           (min(symbol) IS DISTINCT FROM max(symbol)) OR (min(name) IS DISTINCT FROM max(name))
             OR (min(decimals) IS DISTINCT FROM max(decimals)) AS tok_cols_differ,
           min(from_addr_type) IS DISTINCT FROM max(from_addr_type) AS from_type_differs,
           min(to_addr_type) IS DISTINCT FROM max(to_addr_type) AS to_type_differs
    FROM %s WHERE %s
    GROUP BY block_number, transaction_hash, token_address, erc20_from, erc20_to, raw_value", src, win))
  raw_n <- dbGetQuery(con, sprintf("SELECT COUNT(*) AS n FROM %s WHERE %s", src, win))$n
  x <- dbGetQuery(con, "SELECT COUNT(*) AS keys, SUM(multiplicity) AS rows_raw,
      COUNT(*) FILTER (WHERE multiplicity = 1) AS keys_m1, COUNT(*) FILTER (WHERE multiplicity = 2) AS keys_m2,
      COUNT(*) FILTER (WHERE multiplicity = 3) AS keys_m3, COUNT(*) FILTER (WHERE multiplicity >= 4) AS keys_m4p,
      COALESCE(SUM(multiplicity) FILTER (WHERE multiplicity = 2), 0) AS rows_m2,
      COALESCE(SUM(multiplicity) FILTER (WHERE multiplicity = 3), 0) AS rows_m3,
      COALESCE(SUM(multiplicity) FILTER (WHERE multiplicity >= 4), 0) AS rows_m4p,
      MAX(multiplicity) AS max_multiplicity,
      COUNT(*) FILTER (WHERE multiplicity > 1 AND tok_cols_differ) AS keys_tok_cols_differ,
      COUNT(*) FILTER (WHERE multiplicity > 1 AND from_type_differs) AS keys_from_type_differs,
      COUNT(*) FILTER (WHERE multiplicity > 1 AND to_type_differs) AS keys_to_type_differs FROM g")
  if (!isTRUE(as.numeric(x$rows_raw) == as.numeric(raw_n)))
    stop(sprintf("ym %d: SUM(multiplicity) %s != raw rows %s -- the copy would not carry the raw mass", ym, x$rows_raw, raw_n))
  dir.create(dirname(dst), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(dst, ".tmp")
  dbExecute(con, sprintf("COPY (SELECT r.block_timestamp AS block_timestamp, block_number, transaction_hash, token_address,
      r.symbol AS symbol, r.name AS name, r.decimals AS decimals, erc20_from, erc20_to, raw_value,
      r.from_addr_type AS from_addr_type, r.to_addr_type AS to_addr_type, r.amount AS amount,
      CAST(multiplicity AS INTEGER) AS multiplicity FROM g) TO '%s' (FORMAT PARQUET, COMPRESSION ZSTD)", q(tmp)))
  file.rename(tmp, dst)
  x$ym <- ym; x$raw_rows <- raw_n; x$files_read <- length(fs)
  for (k in names(x)) x[[k]] <- as.numeric(x[[k]])
  D <- rbind(D, x); utils::write.csv(D, DIAG, row.names = FALSE)
  stamp(sprintf("ym %d: %s raw rows -> %s keys (%.2f%% merged) from %d file(s)", ym, format(raw_n, big.mark = ","),
                format(x$keys, big.mark = ","), 100 * (1 - x$keys / raw_n), length(fs)))
}
dbExecute(con, "DROP TABLE IF EXISTS g")

# ---- the set's md5 --------------------------------------------------------------------------------
parts <- sort(Sys.glob(file.path(OUTE, "ym=*", "part.parquet")))
rel <- sub(paste0("^", OUTE, "/?"), "", parts)
h <- vapply(parts, md5, "")
lines <- sprintf("%s  %s", h, rel)
# the set's md5 = the md5 of these listing lines (md5, two spaces, path; sorted by path; LF-terminated)
lst <- tempfile(); writeLines(lines, lst); set_md5 <- unname(tools::md5sum(lst))
writeLines(c(sprintf("erc20_dedup: %d month files; SET MD5 (md5 of the listing lines below, LF-terminated) = %s",
                     length(parts), set_md5), lines), file.path(OUTE, "_MANIFEST.txt"))
tot <- dbGetQuery(con, sprintf("SELECT COUNT(*) AS keys, SUM(multiplicity) AS rows_raw FROM read_parquet('%s')",
                               q(file.path(OUTE, "ym=*", "part.parquet"))))
stamp(sprintf("DONE: %d files | keys %s | raw rows carried %s (raw extract %s) | set md5 %s", length(parts),
              format(tot$keys, big.mark = ","), format(tot$rows_raw, big.mark = ","), format(sum(fr$n), big.mark = ","), set_md5))
if (!isTRUE(as.numeric(tot$rows_raw) == sum(as.numeric(fr$n)))) stop("the copy does not carry the raw extract's row mass")
writeLines(set_md5, file.path(OUTR, "erc20_dedup_set_md5.txt"))
