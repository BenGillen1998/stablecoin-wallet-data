#!/usr/bin/env Rscript
# t02_stage.R -- every row of the 19 stablecoins in the deduplicated ERC-20 copy, month by month, into one stage that the
# ranking, the weekly streams and the FIFO events all read. No roster enters here. The stage keeps self-transfers, mints
# and burns, sub-dollar legs and over-cap legs: each later step applies its own stated filter.
#   ETH_DIR DEDUP_DIR DEDUP_SET_MD5 ERC20_SOURCE=dedup [DEDUP_VERIFY_FILES=1] STAGE_DIR OUT_DIR COVERAGE_REF PLAN_JSON [DUCK_*]
# Gates: G1 the copy's set md5 (and every month file's md5 under DEDUP_VERIFY_FILES=1); G2 the certified network totals.
source("t02_lib.R")
OUT <- env_req("OUT_DIR"); ST <- sub("/+$", "", env_req("STAGE_DIR")); ETH <- env_req("ETH_DIR")
DD <- sub("/+$", "", env_req("DEDUP_DIR")); COVREF <- env_req("COVERAGE_REF")
dir.create(OUT, recursive = TRUE, showWarnings = FALSE); dir.create(ST, recursive = TRUE, showWarnings = FALSE)
R0 <- new_report(file.path(OUT, "stage_report.txt"), "t02_stage.R: the 19 stablecoins' rows of the deduplicated copy")
if (!identical(Sys.getenv("ERC20_SOURCE"), "dedup")) stop("ERC20_SOURCE must be 'dedup'")
source("erc20_source.R")
S <- erc20_source(ETH)
say(R0, "plan   : %s md5 %s", Sys.getenv("PLAN_JSON", "analysis_plan.json"), md5(Sys.getenv("PLAN_JSON", "analysis_plan.json")))
say(R0, "script : t02_stage.R md5 %s | erc20_source.R md5 %s", md5("t02_stage.R"), md5("erc20_source.R"))
say(R0, "extract: %s", S$label)
gate(R0, "G1 the copy's set md5 is the plan's", identical(S$set_md5, P$erc20_dedup_set_md5), S$set_md5)
gate(R0, "G1 every month file was md5-checked against the manifest", identical(Sys.getenv("DEDUP_VERIFY_FILES"), "1"), "DEDUP_VERIFY_FILES", hard = FALSE)
gate(R0, "the coin table has 19 distinct contracts", nrow(SC_COINS) == 19L && !anyDuplicated(SC_COINS$token_address))
files <- sort(Sys.glob(file.path(DD, "ym=*", "part.parquet")))
ym <- sub("^.*ym=([0-9]{6}).*$", "\\1", files)
say(R0, "months : %d files, %s .. %s", length(files), ym[1], ym[length(ym)])
con <- duck_open(); on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)
duckdb_register(con, "coins", SC_COINS, overwrite = TRUE)
FP <- paste("v1", S$set_md5, P$win_hi, paste(SC_COINS$token_address, SC_COINS$decimals, collapse = ","), sep = "|")
MK <- file.path(ST, "_STAGE_DONE")
if (file.exists(MK) && !identical(readLines(MK, warn = FALSE), FP)) stop("REFUSING: ", ST, " holds a stage for a different scan")
if (!file.exists(MK)) {
  for (i in seq_along(files)) {
    d <- file.path(ST, sprintf("ym=%s", ym[i])); dst <- file.path(d, "part.parquet")
    if (file.exists(dst)) { stamp(sprintf("ym=%s already staged", ym[i])); next }
    dir.create(d, showWarnings = FALSE)
    dbExecute(con, sprintf("
      COPY (
        SELECT CAST(e.block_timestamp AS TIMESTAMP) AS ts,
               lower(e.erc20_from) AS from_w, lower(e.erc20_to) AS to_w, c.symbol AS symbol,
               TRY_CAST(e.raw_value AS DOUBLE) / POWER(10.0, c.decimals) AS amount,
               lower(CAST(e.transaction_hash AS VARCHAR)) AS tx_hash,
               CAST(e.block_number AS BIGINT) AS block_num,
               CAST(e.multiplicity AS BIGINT) AS m
        FROM read_parquet('%s', hive_partitioning = false) e
        JOIN coins c ON lower(e.token_address) = c.token_address
        WHERE COALESCE(TRY_CAST(e.raw_value AS DOUBLE), 0) > 0
          AND e.block_timestamp < TIMESTAMP '%s'
      ) TO '%s' (FORMAT PARQUET, COMPRESSION ZSTD)", q(files[i]), P$win_hi, q(paste0(dst, ".tmp"))))
    file.rename(paste0(dst, ".tmp"), dst)
    stamp(sprintf("ym=%s staged", ym[i]))
  }
  writeLines(FP, MK)
}
SR <- stage_rel(ST)
ns <- dbGetQuery(con, sprintf("SELECT COUNT(*) AS n, COUNT(*) FILTER (WHERE ts < TIMESTAMP '%s') AS n_pre, COUNT(*) FILTER (WHERE %s) AS n_win,
  COUNT(*) FILTER (WHERE %s AND from_w = to_w) AS n_self_win,
  COUNT(*) FILTER (WHERE tx_hash IS NULL OR block_num IS NULL OR from_w IS NULL OR to_w IS NULL OR amount IS NULL) AS n_null,
  COUNT(DISTINCT symbol) AS n_sym FROM %s", P$win_lo, WINDOW_SQL, WINDOW_SQL, SR))
say(R0, "stage  : %s rows | %s pre-window | %s in window, of them %s self-transfers | %s rows with a NULL key | %d symbols",
    f0(ns$n), f0(ns$n_pre), f0(ns$n_win), f0(ns$n_self_win), f0(ns$n_null), as.integer(ns$n_sym))
gate(R0, "the stage has no NULL key column", ns$n_null == 0)
# ---- G2: the certified network totals, cell by cell --------------------------------------------------------------
A <- dbGetQuery(con, sprintf("
  SELECT CAST(date_part('year', ts) AS INTEGER) AS yr, symbol, amount >= %g AS fl,
         (from_w = '%s' OR to_w = '%s') AS zero_end,
         CAST(SUM(m) AS DOUBLE) AS n_raw, CAST(COUNT(*) AS DOUBLE) AS n_dd, SUM(m * amount) AS usd_raw, SUM(amount) AS usd_dd
  FROM %s WHERE %s AND from_w <> to_w GROUP BY ALL", FLOOR, ZERO, ZERO, SR, WINDOW_SQL))
A$tok <- tok_group(A$symbol)
REF <- utils::read.csv(COVREF, stringsAsFactors = FALSE, colClasses = c(cut = "character"))
REF <- REF[REF$version %in% c("raw", "dedup"), ]
cell <- function(r) {
  k <- rep(TRUE, nrow(A))
  if (r$ends == "excluding mints and burns") k <- k & !A$zero_end
  if (r$floor == "floored $1") k <- k & A$fl
  if (r$cut_type == "token") k <- k & A$tok == r$cut
  if (r$cut_type == "year") k <- k & as.character(A$yr) == r$cut
  c(legs = sum(if (r$version == "raw") A$n_raw[k] else A$n_dd[k]), usd = sum(if (r$version == "raw") A$usd_raw[k] else A$usd_dd[k]))
}
cmp <- t(vapply(seq_len(nrow(REF)), function(i) cell(REF[i, ]), c(legs = 0, usd = 0)))
bad_l <- sum(cmp[, "legs"] != REF$network_legs); bad_u <- sum(abs(cmp[, "usd"] - REF$network_usd) > 1e-9 * pmax(abs(REF$network_usd), 1))
say(R0, "G2: %d certified cells (raw and deduplicated; floored and not; with and without mints and burns; pooled, token, year) from %s md5 %s", nrow(REF), COVREF, md5(COVREF))
gate(R0, "G2 network legs equal the certified file in every cell", bad_l == 0, sprintf("%d cell(s) differ", bad_l))
gate(R0, "G2 network dollars within 1e-9 of the certified file in every cell", bad_u == 0, sprintf("%d cell(s) differ", bad_u))
pk <- REF$cut_type == "pooled" & REF$version == "dedup" & REF$ends == "excluding mints and burns" & REF$floor == "floored $1"
if (any(pk)) say(R0, "  deduplicated, at least $1, excluding mints and burns: %s legs, $%s", f0(cmp[pk, "legs"]), f0(cmp[pk, "usd"]))
# ---- the premise of the leg cap: what lies above it, and above a tenth of it ---------------------------------------
LG <- dbGetQuery(con, sprintf("
  SELECT symbol, (from_w = '%s' OR to_w = '%s') AS zero_end, amount > %g AS over_cap, %s AS in_window,
         COUNT(*) AS legs, SUM(amount) AS usd, MIN(amount) AS min_usd, MAX(amount) AS max_usd
  FROM %s WHERE amount > 1e11 GROUP BY ALL ORDER BY usd DESC", ZERO, ZERO, CAP, WINDOW_SQL, SR))
write_csv_doc(LG, file.path(OUT, "stage_large_legs.csv"), c(
  "Stablecoin legs with par value above $1e11, all dates in the stage, by token, zero-address end, over the plan's $1e12 cap, in window.",
  "Denominator: none (counts of rows, dollars at par). Units: legs, dollars at par."))
say(R0, "legs above $1e11: %s rows, of which over the $%g cap: %s rows | over the cap with no zero-address end: %s rows",
    f0(sum(LG$legs)), CAP, f0(sum(LG$legs[LG$over_cap])), f0(sum(LG$legs[LG$over_cap & !LG$zero_end])))
MX <- dbGetQuery(con, sprintf("SELECT symbol, COUNT(*) AS legs, MAX(amount) AS max_all,
  MAX(amount) FILTER (WHERE NOT (from_w = '%s' OR to_w = '%s')) AS max_nozero FROM %s WHERE %s GROUP BY 1 ORDER BY 3 DESC", ZERO, ZERO, SR, WINDOW_SQL))
write_csv_doc(MX, file.path(OUT, "stage_max_leg_by_token.csv"), c(
  "Largest in-window leg per token at par, all legs and excluding zero-address legs. Denominator: none. Units: dollars at par; legs = rows."))
# ---- the stage's own md5 listing -----------------------------------------------------------------------------------
sf <- sort(Sys.glob(file.path(ST, "ym=*", "part.parquet")))
lst <- sprintf("%s  %s", unname(tools::md5sum(sf)), substring(sf, nchar(ST) + 2L))
writeLines(lst, file.path(OUT, "stage_files_md5.txt"))
say(R0, "stage set md5 %s over %d files (stage_files_md5.txt)", md5(file.path(OUT, "stage_files_md5.txt")), length(sf))
flush_report(R0)
cat("ALL GATES PASSED\n")
