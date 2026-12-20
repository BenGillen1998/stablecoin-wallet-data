#!/usr/bin/env Rscript
# ============================================================
# traces_dup_check.R -- note A, item 5: are the Ether traces duplicated the way the ERC-20 export is?
#
# Key: (transaction_hash, trace_address), the identity of a trace inside its transaction. Rows without a
# transaction hash (block and uncle rewards, genesis) have no such identity; they are keyed by
# (block_number, trace_type, reward_type, to_address, value_wei, trace_address) and reported apart.
# Expect zero duplicated rows. If not zero, the ranking and the Ether streams read duplicated legs and
# notes B and C must not start.
#
# One pass over eth/trace into a month-partitioned stage of 64-bit hashes (the extract is 11.8 billion
# rows), then month by month: rows, keys, extra rows (rows - keys), their value, and how many duplicated
# keys are exact copies (every column equal) rather than different rows sharing a key.
#
#   ETH_DIR OUT_DIR_T STAGE_DIR [DUCK_TMP DUCK_MEM DUCK_THREADS] Rscript traces_dup_check.R
# ============================================================
suppressMessages({ library(DBI); library(duckdb) })
e <- function(k) { v <- Sys.getenv(k); if (!nzchar(v)) stop(k, " is not set"); v }
ETH <- e("ETH_DIR"); OUT <- e("OUT_DIR_T"); STG <- e("STAGE_DIR")
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
L <- character(0); say <- function(...) { l <- sprintf(...); cat(l, "\n"); L <<- c(L, l) }
stamp <- function(m) cat(sprintf("[%s] %s\n", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), m))
md5 <- function(f) unname(tools::md5sum(f))
con <- dbConnect(duckdb::duckdb()); on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)
if (nzchar(Sys.getenv("DUCK_TMP"))) dbExecute(con, sprintf("PRAGMA temp_directory='%s';", Sys.getenv("DUCK_TMP")))
if (nzchar(Sys.getenv("DUCK_MEM"))) dbExecute(con, sprintf("PRAGMA memory_limit='%s';", Sys.getenv("DUCK_MEM")))
if (nzchar(Sys.getenv("DUCK_THREADS"))) dbExecute(con, sprintf("PRAGMA threads=%d;", as.integer(Sys.getenv("DUCK_THREADS"))))
dbExecute(con, "PRAGMA preserve_insertion_order=false;")
G <- file.path(ETH, "trace", "*.parquet")
say("traces_dup_check.R (note A, item 5) | %s | slurm job %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), Sys.getenv("SLURM_JOB_ID", "n/a"))
if (file.exists("traces_dup_check.R")) say("script : traces_dup_check.R md5 %s", md5("traces_dup_check.R"))
say("extract: %s (%d files)", G, length(Sys.glob(G)))
MK <- file.path(STG, "_STAGE_DONE")
if (!file.exists(MK)) {
  if (dir.exists(STG)) unlink(STG, recursive = TRUE); dir.create(STG, recursive = TRUE)
  stamp("[1] one pass over the traces into a month-partitioned stage of hashes ...")
  dbExecute(con, sprintf("
  COPY (
    SELECT CAST(strftime(block_timestamp, '%%Y%%m') AS INTEGER) AS ym,
           (tx_hash IS NULL) AS no_tx,
           CASE WHEN tx_hash IS NULL
                THEN hash('reward', block_number, trace_type, reward_type, to_address, CAST(value_wei AS VARCHAR), trace_address)
                ELSE hash(tx_hash, trace_address) END AS kh,
           hash(block_timestamp, block_number, tx_hash, tx_index, from_address, to_address, trace_address, gas, gas_used,
                trace_type, call_type, reward_type, CAST(value_wei AS VARCHAR), from_addr_type, to_addr_type) AS rh,
           CAST(value_eth AS DOUBLE) AS v,
           COALESCE(value_wei > 0, FALSE) AS pos
    FROM read_parquet('%s')
  ) TO '%s' (FORMAT PARQUET, PARTITION_BY (ym), COMPRESSION ZSTD)", G, STG))
  writeLines("done", MK)
  stamp("[1] stage written")
} else stamp("[1] stage exists -- reusing it")
parts <- sort(Sys.glob(file.path(STG, "ym=*")))
say("stage  : %d month partitions", length(parts))
stamp("[2] month by month ...")
M <- do.call(rbind, lapply(parts, function(p) {
  ym <- as.integer(sub("^ym=", "", basename(p)))
  x <- dbGetQuery(con, sprintf("
    WITH r AS (SELECT kh, no_tx, rh, COUNT(*) AS c, MAX(v) AS vmax, MIN(v) AS vmin, BOOL_OR(pos) AS pos
               FROM read_parquet('%s') GROUP BY kh, no_tx, rh),
         -- two plain aggregations, never COUNT(DISTINCT) over ~2e8 groups (it overshoots the memory limit)
         k AS (SELECT kh, no_tx, SUM(c) AS n, COUNT(*) AS n_rows_distinct, MAX(vmax) AS v, BOOL_OR(pos) AS pos,
                      MAX(vmax) - MIN(vmin) AS v_spread
               FROM r GROUP BY kh, no_tx)
    SELECT no_tx, COUNT(*) AS keys, SUM(n) AS rows, SUM(n - 1) AS extra_rows,
           SUM(n) FILTER (WHERE pos) AS rows_pos, SUM(n - 1) FILTER (WHERE pos) AS extra_rows_pos,
           SUM(v * n) AS value_eth, SUM(v * (n - 1)) AS extra_value_eth,
           COUNT(*) FILTER (WHERE n > 1) AS dup_keys,
           COUNT(*) FILTER (WHERE n > 1 AND n_rows_distinct = 1) AS dup_keys_exact_copies,
           COUNT(*) FILTER (WHERE n > 1 AND v_spread > 0) AS dup_keys_value_differs,
           MAX(n) AS max_rows_per_key
    FROM k GROUP BY no_tx", file.path(p, "*.parquet")))
  x$ym <- ym; x
}))
for (k in setdiff(names(M), c("no_tx", "ym"))) M[[k]] <- as.numeric(M[[k]])
M[is.na(M)] <- 0
utils::write.csv(M, file.path(OUT, "traces_dup_by_month.csv"), row.names = FALSE)
M$yr <- M$ym %/% 100
Y <- stats::aggregate(cbind(rows, keys, extra_rows, rows_pos, extra_rows_pos, value_eth, extra_value_eth, dup_keys,
                            dup_keys_exact_copies, dup_keys_value_differs) ~ yr + no_tx, data = M, FUN = sum)
utils::write.csv(Y, file.path(OUT, "traces_dup_by_year.csv"), row.names = FALSE)
f <- function(x) formatC(x, format = "f", digits = 0, big.mark = ",")
say(""); say("=== duplicated rows by year (key: transaction_hash, trace_address) ===")
say("  %-6s %16s %14s %9s %14s %9s %12s", "year", "rows", "extra rows", "share", "extra, value>0", "share", "value share")
for (y in sort(unique(Y$yr))) {
  x <- Y[Y$yr == y & !Y$no_tx, ]
  say("  %-6s %16s %14s %8.4f%% %14s %8.4f%% %11.4f%%", y, f(x$rows), f(x$extra_rows), 100 * x$extra_rows / x$rows,
      f(x$extra_rows_pos), 100 * x$extra_rows_pos / max(x$rows_pos, 1), 100 * x$extra_value_eth / max(x$value_eth, 1e-300))
}
T <- colSums(Y[!Y$no_tx, setdiff(names(Y), c("yr", "no_tx"))])
say("  %-6s %16s %14s %8.4f%% %14s %8.4f%% %11.4f%%", "ALL", f(T[["rows"]]), f(T[["extra_rows"]]), 100 * T[["extra_rows"]] / T[["rows"]],
    f(T[["extra_rows_pos"]]), 100 * T[["extra_rows_pos"]] / max(T[["rows_pos"]], 1), 100 * T[["extra_value_eth"]] / max(T[["value_eth"]], 1e-300))
say("  duplicated keys: %s, of which exact copies (every column equal): %s; with differing value: %s",
    f(T[["dup_keys"]]), f(T[["dup_keys_exact_copies"]]), f(T[["dup_keys_value_differs"]]))
R <- colSums(Y[Y$no_tx, setdiff(names(Y), c("yr", "no_tx")), drop = FALSE])
say("  rows without a transaction hash (rewards): %s, extra on their own key %s", f(R[["rows"]]), f(R[["extra_rows"]]))
say("")
say(if (T[["extra_rows"]] == 0) "VERDICT: ZERO duplicated trace rows -- notes B and C may read the traces as they are." else
    "VERDICT: DUPLICATED TRACE ROWS FOUND -- STOP: notes B and C must not start until Ben decides (the ranking and the Ether streams read these legs).")
say("(the panel md5 64b3f5ee and balance rule \"M <= 1e-6 at $0 OR $1\" do not enter: this counts extract rows.)")
writeLines(L, file.path(OUT, "traces_dup_check.txt"))
