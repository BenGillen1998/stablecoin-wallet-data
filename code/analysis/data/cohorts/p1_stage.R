#!/usr/bin/env Rscript
# p1_stage.R -- corrected-data paper update, P1. The corrected stablecoin stage: T02's stage (t02_stage.R, every row of the 19 stablecoins in the
# deduplicated ERC-20 copy) with T4's correction applied network-wide, so cohort RANKING inputs and every roster's flows are repaired, not just the
# baseline roster's. Edits against t02_stage.R (logged in P1_DIFFS.md):
#   (1) each row carries g, the genuine copies T4's factorisation infers (t04_gfactor.R): with t = 1 for every token and c(a) an address's smallest
#       residual multiplicity over the 20 tokens (T4's table cfac/b*.parquet, hash(address) as T4 hashed it), a row with m > 1, raw value > 0,
#       sender != receiver, m > p = c(from) c(to) and m divisible by p stands for g = m / p transfers; every other row for g = 1;
#   (2) the legs at TUSD's legacy contract and sUSD's older proxy are added as TUSD and sUSD rows with g = 1, under T4's filter (t04_legacy.R:
#       raw value > 0, before 2025-01-01, sender != receiver), flagged legacy = TRUE;
#   (3) gates: the non-legacy rows are T02's stage, month by month; on the baseline roster the restored copies are T4's t04_extra_legs.parquet and the
#       legacy rows T4's t04_legacy_legs.parquet, wallet by wallet; T4's address factors are the certified factorisation.
#   DEDUP_DIR CFAC_GLOB T02_STAGE_DIR T04_EXTRA T04_LEGACY ROSTER_T04 STAGE_DIR OUT_DIR PLAN_JSON [DUCK_*]
source("t02_lib.R")
OUT <- env_req("OUT_DIR"); ST <- sub("/+$", "", env_req("STAGE_DIR")); DD <- sub("/+$", "", env_req("DEDUP_DIR")); CF <- env_req("CFAC_GLOB")
T2 <- sub("/+$", "", env_req("T02_STAGE_DIR")); XE <- env_req("T04_EXTRA"); XL <- env_req("T04_LEGACY")
dir.create(OUT, recursive = TRUE, showWarnings = FALSE); dir.create(ST, recursive = TRUE, showWarnings = FALSE)
R0 <- new_report(file.path(OUT, "p1_stage_report.txt"), "p1_stage.R: the corrected stablecoin stage (T4's copies and legacy legs, network-wide)")
say(R0, "script : p1_stage.R md5 %s | t02_lib.R md5 %s | rt_lib.R md5 %s | plan md5 %s", md5("p1_stage.R"), md5("t02_lib.R"), md5("rt_lib.R"), md5(Sys.getenv("PLAN_JSON", "analysis_plan.json")))
manifest(R0, list(t04_extra_legs = XE, t04_legacy_legs = XL, roster_t04 = env_req("ROSTER_T04")))
SET <- sub(".*= ([0-9a-f]{32})$", "\\1", readLines(file.path(DD, "_MANIFEST.txt"), n = 1L))
gate(R0, "G1 the deduplicated copy is the plan's set md5 f35e7e69", identical(SET, P$erc20_dedup_set_md5), SET)
gate(R0, "the coin table has 19 distinct contracts", nrow(SC_COINS) == 19L && !anyDuplicated(SC_COINS$token_address))
con <- duck_open(); on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)
duckdb_register(con, "coins", SC_COINS, overwrite = TRUE)
LEG <- data.frame(symbol = c("TUSD", "sUSD"), legacy = c("0x8dd5fbce2f6a956c3022ba3663759011dd51e73e", "0x57ab1e02fee23774580c119740129eac7081e9d3"), decimals = c(18, 18), stringsAsFactors = FALSE)
duckdb_register(con, "leg", LEG, overwrite = TRUE)
# ---- T4's address factors: the certified factorisation, then only the addresses with c > 1 (every other address has c = 1)
cs <- dbGetQuery(con, sprintf("SELECT COUNT(*) AS addresses, COUNT(*) FILTER (WHERE c > 1) AS dup, MAX(c) AS max_c FROM read_parquet('%s')", q(CF)))
gate(R0, "T4's address factors are the certified factorisation: 61,322,991 addresses, 24,564 with c > 1, largest 723", as.numeric(cs$addresses) == 61322991 && as.numeric(cs$dup) == 24564 && as.numeric(cs$max_c) == 723,
     sprintf("%s, %s, %s", cs$addresses, cs$dup, cs$max_c))
dbExecute(con, sprintf("CREATE OR REPLACE TEMP TABLE cbig AS SELECT a, CAST(c AS BIGINT) AS c FROM read_parquet('%s') WHERE c > 1", q(CF)))
# ---- the stage, month by month
files <- sort(Sys.glob(file.path(DD, "ym=*", "part.parquet"))); ym <- sub("^.*ym=([0-9]{6}).*$", "\\1", files)
say(R0, "months : %d files, %s .. %s", length(files), ym[1], ym[length(ym)])
FP <- paste("p1v1", SET, P$win_hi, paste(SC_COINS$token_address, SC_COINS$decimals, collapse = ","), paste(LEG$legacy, collapse = ","), sprintf("cfac %s/%s/%s", cs$addresses, cs$dup, cs$max_c), sep = "|")
MK <- file.path(ST, "_STAGE_DONE")
if (file.exists(MK) && !identical(readLines(MK, warn = FALSE), FP)) stop("REFUSING: ", ST, " holds a stage for a different scan")
if (!file.exists(MK)) {
  for (i in seq_along(files)) {
    d <- file.path(ST, sprintf("ym=%s", ym[i])); dst <- file.path(d, "part.parquet")
    if (file.exists(dst)) { stamp(sprintf("ym=%s already staged", ym[i])); next }
    dir.create(d, showWarnings = FALSE)
    dbExecute(con, sprintf("
      COPY (
        WITH e AS (
          SELECT CAST(e.block_timestamp AS TIMESTAMP) AS ts, lower(e.erc20_from) AS from_w, lower(e.erc20_to) AS to_w, c.symbol AS symbol,
                 TRY_CAST(e.raw_value AS DOUBLE) / POWER(10.0, c.decimals) AS amount, lower(CAST(e.transaction_hash AS VARCHAR)) AS tx_hash,
                 CAST(e.block_number AS BIGINT) AS block_num, CAST(e.multiplicity AS BIGINT) AS m, hash(e.erc20_from) AS fh, hash(e.erc20_to) AS th
          FROM read_parquet('%1$s', hive_partitioning = false) e JOIN coins c ON lower(e.token_address) = c.token_address
          WHERE COALESCE(TRY_CAST(e.raw_value AS DOUBLE), 0) > 0 AND e.block_timestamp < TIMESTAMP '%2$s')
        SELECT ts, from_w, to_w, symbol, amount, tx_hash, block_num, m, CAST(1 AS BIGINT) AS g, FALSE AS legacy FROM e WHERE m = 1
        UNION ALL
        SELECT ts, from_w, to_w, symbol, amount, tx_hash, block_num, m,
               CAST(CASE WHEN from_w <> to_w AND m > COALESCE(cf.c, 1) * COALESCE(ct.c, 1) AND m %% (COALESCE(cf.c, 1) * COALESCE(ct.c, 1)) = 0
                         THEN m // (COALESCE(cf.c, 1) * COALESCE(ct.c, 1)) ELSE 1 END AS BIGINT) AS g, FALSE AS legacy
        FROM e LEFT JOIN cbig cf ON cf.a = e.fh LEFT JOIN cbig ct ON ct.a = e.th WHERE e.m > 1
        UNION ALL
        SELECT CAST(e.block_timestamp AS TIMESTAMP), lower(e.erc20_from), lower(e.erc20_to), l.symbol, TRY_CAST(e.raw_value AS DOUBLE) / POWER(10.0, l.decimals),
               lower(CAST(e.transaction_hash AS VARCHAR)), CAST(e.block_number AS BIGINT), CAST(e.multiplicity AS BIGINT), CAST(1 AS BIGINT), TRUE
        FROM read_parquet('%1$s', hive_partitioning = false) e JOIN leg l ON lower(e.token_address) = l.legacy
        WHERE COALESCE(TRY_CAST(e.raw_value AS DOUBLE), 0) > 0 AND e.block_timestamp < TIMESTAMP '%2$s' AND lower(e.erc20_from) <> lower(e.erc20_to)
      ) TO '%3$s' (FORMAT PARQUET, COMPRESSION ZSTD)", q(files[i]), P$win_hi, q(paste0(dst, ".tmp"))))
    file.rename(paste0(dst, ".tmp"), dst); stamp(sprintf("ym=%s staged", ym[i]))
  }
  writeLines(FP, MK)
}
SR <- stage_rel(ST); TR <- stage_rel(T2)
# ---- G-a: the non-legacy rows are T02's stage, month by month
A <- dbGetQuery(con, sprintf("SELECT strftime(ts, '%%Y%%m') AS ym, COUNT(*) AS n, SUM(amount) AS usd, SUM(m) AS msum FROM %s WHERE NOT legacy GROUP BY 1", SR))
B <- dbGetQuery(con, sprintf("SELECT strftime(ts, '%%Y%%m') AS ym, COUNT(*) AS n, SUM(amount) AS usd, SUM(m) AS msum FROM %s GROUP BY 1", TR))
j <- match(B$ym, A$ym)
gate(R0, "G-a the stage's non-legacy rows are T02's stage, month by month (rows, multiplicities, dollars)",
     nrow(A) == nrow(B) && !anyNA(j) && all(A$n[j] == B$n) && all(A$msum[j] == B$msum) && all(abs(A$usd[j] - B$usd) <= 1e-9 * pmax(abs(B$usd), 1)),
     sprintf("%d months; rows %s vs %s", nrow(A), f0(sum(A$n)), f0(sum(B$n))))
# ---- G-b: on T4's roster, the restored copies are T4's extra legs, wallet by wallet
ro <- readRDS(env_req("ROSTER_T04")); rw <- unique(tolower(as.character(ro$wallet))); rw <- rw[grepl(ADDR_RE, rw)]
gate(R0, "T4's roster has 1,000 wallets", length(rw) == 1000L, sprintf("%d", length(rw)))
register_roster(con, "rost", rw)
mine <- dbGetQuery(con, sprintf("
  WITH k AS (SELECT * FROM %s WHERE NOT legacy AND g > 1)
  SELECT wallet, symbol, dir, COUNT(*) AS keys, SUM(g) AS gsum, SUM((g - 1) * amount) AS extra FROM (
    SELECT to_w AS wallet, symbol, 1 AS dir, g, amount FROM k WHERE to_w IN (SELECT wallet FROM rost)
    UNION ALL SELECT from_w AS wallet, symbol, -1 AS dir, g, amount FROM k WHERE from_w IN (SELECT wallet FROM rost)) GROUP BY 1, 2, 3", SR))
t4 <- dbGetQuery(con, sprintf("SELECT lower(wallet) AS wallet, symbol, dir, COUNT(*) AS keys, SUM(g) AS gsum, SUM(amount) AS extra FROM read_parquet('%s') GROUP BY 1, 2, 3", q(XE)))
km <- paste(mine$wallet, mine$symbol, mine$dir); kt <- paste(t4$wallet, t4$symbol, t4$dir); jj <- match(kt, km)
gate(R0, "G-b on the roster, every T4 extra-leg cell is here with the same keys, copies and dollars, and nothing else",
     length(km) == length(kt) && !anyNA(jj) && all(mine$keys[jj] == t4$keys) && all(mine$gsum[jj] == t4$gsum) && all(abs(mine$extra[jj] - t4$extra) <= 1e-9 * pmax(abs(t4$extra), 1)),
     sprintf("%d cells here, %d in T4; keys %s vs %s; extra $%.6e vs $%.6e", length(km), length(kt), f0(sum(mine$keys)), f0(sum(t4$keys)), sum(mine$extra), sum(t4$extra)))
# ---- G-c: on the roster, the legacy rows are T4's legacy legs
ml <- dbGetQuery(con, sprintf("
  WITH k AS (SELECT * FROM %s WHERE legacy)
  SELECT wallet, symbol, dir, COUNT(*) AS legs, SUM(amount) AS usd FROM (
    SELECT to_w AS wallet, symbol, 1 AS dir, amount FROM k WHERE to_w IN (SELECT wallet FROM rost)
    UNION ALL SELECT from_w AS wallet, symbol, -1 AS dir, amount FROM k WHERE from_w IN (SELECT wallet FROM rost)) GROUP BY 1, 2, 3", SR))
tl <- dbGetQuery(con, sprintf("SELECT lower(wallet) AS wallet, symbol, dir, COUNT(*) AS legs, SUM(amount) AS usd FROM read_parquet('%s') GROUP BY 1, 2, 3", q(XL)))
km <- paste(ml$wallet, ml$symbol, ml$dir); kt <- paste(tl$wallet, tl$symbol, tl$dir); jj <- match(kt, km)
gate(R0, "G-c on the roster, the legacy rows are T4's legacy legs, cell by cell",
     length(km) == length(kt) && !anyNA(jj) && all(ml$legs[jj] == tl$legs) && all(abs(ml$usd[jj] - tl$usd) <= 1e-9 * pmax(abs(tl$usd), 1)),
     sprintf("%d cells here, %d in T4; legs %s vs %s", length(km), length(kt), f0(sum(ml$legs)), f0(sum(tl$legs))))
# ---- what the correction adds, network-wide, in the window
N <- dbGetQuery(con, sprintf("SELECT symbol, legacy, COUNT(*) AS rows, COUNT(*) FILTER (WHERE g > 1) AS rows_g, SUM(g) AS transfers, SUM(amount) AS usd_one, SUM(g * amount) AS usd_g,
  SUM((g - 1) * amount) AS usd_extra, MAX(g) AS max_g FROM %s WHERE %s GROUP BY 1, 2 ORDER BY usd_extra DESC", SR, WINDOW_SQL))
write_csv_doc(N, file.path(OUT, "p1_stage_correction_by_token.csv"), c(
  "p1: what the correction adds network-wide in the window [2020-01-01, 2025-01-01), by token. rows: deduplicated rows; rows_g: rows standing for g > 1 transfers; transfers: sum of g.",
  "usd_one: dollars at par counting each row once; usd_g: counting g copies; usd_extra: the restored copies. legacy rows: TUSD's legacy contract and sUSD's older proxy, g = 1. No floor, no cap applied here."))
say(R0, "network, in window: %s rows (%s legacy) stand for %s transfers; restored copies $%.6e; legacy rows $%.6e",
    f0(sum(N$rows)), f0(sum(N$rows[N$legacy])), f0(sum(N$transfers)), sum(N$usd_extra), sum(N$usd_one[N$legacy]))
sf <- sort(Sys.glob(file.path(ST, "ym=*", "part.parquet")))
writeLines(sprintf("%s  %s", unname(tools::md5sum(sf)), substring(sf, nchar(ST) + 2L)), file.path(OUT, "stage_files_md5.txt"))
say(R0, "stage set md5 %s over %d files (stage_files_md5.txt)", md5(file.path(OUT, "stage_files_md5.txt")), length(sf))
flush_report(R0)
cat("ALL GATES PASSED\n")
