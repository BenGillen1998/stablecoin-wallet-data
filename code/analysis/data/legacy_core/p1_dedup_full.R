#!/usr/bin/env Rscript
# ============================================================
# p1_dedup_full.R -- P1's ranking over THE WHOLE POPULATION with the trace copies removed (Ben, 2026-10-06:
# "do the full p1 rerun"). The scoped copy (trace_dd_extract.R) holds only the probe's 32,615 addresses, enough
# to certify the rosters but not the population totals the paper's selection statistics divide by.
#
# P1's legs, verbatim (p1_final_roster.R): trace rows with value > 0, call type not delegatecall, in
# [2020-01-01, 2025-01-01), counted once for the sender and once for the receiver; floored = value >= $1 at the
# weekly price (price_lib.R, edge weeks carried). DEDUPLICATED as the probe deduplicated them: the filtered rows
# grouped on the trace key -- (tx_hash, trace_address), rewards keyed by (block_number, trace_type, reward_type,
# to_address, value_wei, trace_address) -- here as a 128-bit md5 of the key text (the probe used a 64-bit hash);
# a key whose copies differ in sender, receiver or value keeps one of them and is counted.
#
# [0] the population: every address of RANK_PARQUET (= P1's wallet_activity_final.parquet), hashed (64-bit). No
#     two addresses may share a hash -- checked, or the run stops.
# [1] one pass over eth/trace: P1's legs into a month-partitioned stage of (key md5, sender hash, receiver hash,
#     wei, week) on STAGE_DIR (removed by the launcher on success; _STAGE_DONE is reused on a resubmit).
# [2] month by month: per address and side, raw (row by row, as P1 counts) and deduplicated (one row per key)
#     counts and wei, unfloored and floored, written as partial files beside the stage.
# [3] one aggregation over the partials -> wallet_activity_dedup_full.parquet: the DEDUPLICATED metrics under
#     P1's own column names (tx_total_nodc, tx_total_nodc_floor, wei_total_nodc, wei_total_nodc_floor,
#     legs_carried_wk, legs_unpriced) so every reader of P1's file reads this one unchanged, raw_* beside them.
# GATES: G1 the raw counts ARE P1's file, for every one of its addresses (counts exactly, wei to 1e-9 relative),
#        and no address appears on one side only; G2 the deduplicated counts are the probe's (the counts the
#        rosters were certified on) for all of its addresses; G3 this ranking's top ROSTER_N and ranks
#        ROSTER_N+1..BAND_HI, floored and unfloored, are the probe's.
# REPORT: P1's report under deduplication -- the scan, sentinel ranks, the final roster's metric range, what the
#         floor moves -- and the selection statistics beside the raw ones (population totals, the share removed,
#         the top 1,000's and top 10,000's shares, by year).
#
#   ETH_DIR RANK_PARQUET PROBE_CSV PRICE_CSV PRICE_LIB STAGE_DIR OUT_DIR_P1 [ROSTER_N=1000 BAND_HI=10000]
#   [DUCK_TMP DUCK_MEM DUCK_THREADS] Rscript p1_dedup_full.R
# ============================================================
suppressMessages({ library(DBI); library(duckdb) })
e <- function(k) { v <- Sys.getenv(k); if (!nzchar(v)) stop(k, " is not set"); v }
`%||%` <- function(a, b) if (is.null(a) || !nzchar(a)) b else a
ETH <- e("ETH_DIR"); RP <- e("RANK_PARQUET"); PC <- e("PROBE_CSV"); STG <- sub("/+$", "", e("STAGE_DIR"))
OUT <- sub("/+$", "", e("OUT_DIR_P1"))
RN <- as.integer(Sys.getenv("ROSTER_N") %||% "1000"); BH <- as.integer(Sys.getenv("BAND_HI") %||% "10000")
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
L <- character(0); say <- function(fmt, ...) { s <- sprintf(fmt, ...); cat(s, "\n"); L <<- c(L, s) }
stamp <- function(m) cat(sprintf("[%s] %s\n", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), m))
md5 <- function(f) unname(tools::md5sum(f))
q <- function(s) gsub("'", "''", s)
f0 <- function(x) formatC(as.numeric(x), format = "f", digits = 0, big.mark = ",")
REPORT <- file.path(OUT, "p1_dedup_full_report.txt")
finish <- function(status) { writeLines(L, REPORT); quit(save = "no", status = status) }
WIN_LO <- "2020-01-01"; WIN_HI <- "2025-01-01"
SENT <- c("0x0000000000000000000000000000000000000000", "0x000000000000000000000000000000000000dead")
con <- dbConnect(duckdb::duckdb()); on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)
if (nzchar(Sys.getenv("DUCK_TMP"))) dbExecute(con, sprintf("PRAGMA temp_directory='%s';", q(Sys.getenv("DUCK_TMP"))))
if (nzchar(Sys.getenv("DUCK_MEM"))) dbExecute(con, sprintf("PRAGMA memory_limit='%s';", Sys.getenv("DUCK_MEM")))
if (nzchar(Sys.getenv("DUCK_THREADS"))) dbExecute(con, sprintf("PRAGMA threads=%d;", as.integer(Sys.getenv("DUCK_THREADS"))))
dbExecute(con, "PRAGMA preserve_insertion_order=false;")
say("p1_dedup_full.R | %s | slurm job %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), Sys.getenv("SLURM_JOB_ID", "n/a"))
for (s in c("p1_dedup_full.R", Sys.getenv("PRICE_LIB"))) if (file.exists(s)) say("script : %s md5 %s", s, md5(s))
say("(the panel md5 64b3f5ee and the balance rule \"M <= 1e-6 at $0 OR $1\" do not enter: this ranks addresses.)")
say("window [%s, %s) | floor $1 | roster N = %d | band to %d", WIN_LO, WIN_HI, RN, BH)
RAW_GLOB <- file.path(ETH, "trace", "*.parquet")
sch <- dbGetQuery(con, sprintf("DESCRIBE SELECT * FROM read_parquet('%s')", q(Sys.glob(RAW_GLOB)[1])))
if (!"call_type" %in% sch$column_name) stop("the trace extract has no call_type column")
say("extract: %s (%d files)", RAW_GLOB, length(Sys.glob(RAW_GLOB)))

# ---- [0] the population and its hashes ------------------------------------------------------------------
say("ranking: %s md5 %s (P1's full-population aggregate)", RP, md5(RP))
dbExecute(con, sprintf("CREATE OR REPLACE TEMP TABLE pop AS SELECT wallet, hash(wallet) AS h FROM read_parquet('%s') WHERE wallet IS NOT NULL", q(RP)))
pn <- dbGetQuery(con, "SELECT COUNT(*) AS n FROM pop")$n
coll <- dbGetQuery(con, "SELECT COUNT(*) AS n FROM (SELECT h FROM pop GROUP BY h HAVING COUNT(*) > 1)")$n
say("population: %s addresses | address-hash collisions %s", f0(pn), f0(coll))
if (coll > 0) { say("REFUSED: two addresses share a 64-bit hash -- per-address sums would merge them"); finish(1) }

# ---- price table, P1's ------------------------------------------------------------------------------
source(e("PRICE_LIB"))
pw <- load_weekly_price(e("PRICE_CSV"), WIN_LO, WIN_HI, floor_usd = 1, stamp = function(fmt, ...) say(fmt, ...))
duckdb_register(con, "price_tbl", pw[, c("week", "px", "wei_min", "carried")], overwrite = TRUE)

# ---- [1] the stage ---------------------------------------------------------------------------------------
# NULL is spelled <N>, which no trace address, type or hash can be, so a NULL never meets an empty string
KEYTXT <- "CASE WHEN tx_hash IS NULL
    THEN 'reward|' || CAST(block_number AS VARCHAR) || '|' || COALESCE(trace_type, '<N>') || '|' || COALESCE(reward_type, '<N>') || '|' ||
         COALESCE(to_address, '<N>') || '|' || CAST(value_wei AS VARCHAR) || '|' || COALESCE(trace_address, '<N>')
    ELSE tx_hash || '|' || COALESCE(trace_address, '<N>') END"
MK <- file.path(STG, "_STAGE_DONE")
if (!file.exists(MK)) {
  if (dir.exists(STG)) unlink(STG, recursive = TRUE); dir.create(STG, recursive = TRUE)
  invisible(tryCatch(dbExecute(con, "SET partitioned_write_flush_threshold = 131072;"), error = function(e) NULL))
  stamp("[1] one pass over the traces: P1's legs into a month-partitioned stage ...")
  dbExecute(con, sprintf("
  COPY (
    SELECT CAST(strftime(block_timestamp, '%%Y%%m') AS INTEGER) AS ym,
           md5_number(%s) AS k,
           hash(lower(from_address)) AS fh, lower(from_address) IS NULL AS fnull,
           hash(lower(to_address)) AS th, lower(to_address) IS NULL AS tnull,
           CAST(try_cast(value_wei AS DECIMAL(38,0)) AS DOUBLE) AS wei,
           CAST(DATE_TRUNC('week', CAST(block_timestamp AS TIMESTAMP)) AS DATE) AS week
    FROM read_parquet('%s')
    WHERE COALESCE(try_cast(value_wei AS DECIMAL(38,0)), 0) > 0
      AND block_timestamp >= TIMESTAMP '%s' AND block_timestamp < TIMESTAMP '%s'
      AND COALESCE(lower(CAST(call_type AS VARCHAR)), '') <> 'delegatecall'
  ) TO '%s' (FORMAT PARQUET, PARTITION_BY (ym), COMPRESSION ZSTD)", KEYTXT, q(RAW_GLOB), WIN_LO, WIN_HI, q(STG)))
  writeLines("done", MK)
  stamp("[1] stage written")
} else stamp(sprintf("[1] stage exists at %s -- reusing it", STG))
parts <- sort(Sys.glob(file.path(STG, "ym=*")))
say("stage  : %d month partitions", length(parts))

# ---- [2] month by month: per address and side, raw and deduplicated ------------------------------------------
# _partials_v2 (2026-10-06): the kept copy of a key is the SMALLEST (sender hash, receiver hash, wei), not any_value,
# so a rerun gives the same answer; and each month also records which addresses keys with differing copies touch.
# Partials written by the any_value version (_partials/) are not read.
PD <- file.path(STG, "_partials_v2"); dir.create(PD, showWarnings = FALSE)
stamp("[2] month by month ...")
for (p in parts) {
  ym <- as.integer(sub("^ym=", "", basename(p)))
  dst <- file.path(PD, sprintf("p_%d.parquet", ym))
  dtt <- file.path(PD, sprintf("t_%d.parquet", ym))
  if (file.exists(dst) && file.exists(dtt)) { stamp(sprintf("ym %d already aggregated -- skipping", ym)); next }
  src <- sprintf("read_parquet('%s', hive_partitioning = false)", q(file.path(p, "*.parquet")))
  dbExecute(con, sprintf("COPY (
    WITH r AS (SELECT s.k, CASE WHEN s.fnull THEN NULL ELSE s.fh END AS fh, CASE WHEN s.tnull THEN NULL ELSE s.th END AS th,
                      s.wei, (s.wei >= pr.wei_min) AS okf, COALESCE(pr.carried, FALSE) AS cw, (pr.week IS NULL) AS unp
               FROM %s s LEFT JOIN price_tbl pr ON pr.week = s.week),
    raw AS (SELECT fh AS h, wei, okf, cw, unp FROM r WHERE fh IS NOT NULL UNION ALL SELECT th, wei, okf, cw, unp FROM r WHERE th IS NOT NULL),
    k0 AS (SELECT k, min(struct_pack(fh := fh, th := th, wei := wei, okf := okf, cw := cw, unp := unp)) AS v,
                  (MIN(wei) <> MAX(wei)) OR (MIN(fh) IS DISTINCT FROM MAX(fh)) OR (MIN(th) IS DISTINCT FROM MAX(th)) AS differs
           FROM r GROUP BY k),
    k AS (SELECT k, v.fh AS fh, v.th AS th, v.wei AS wei, v.okf AS okf, v.cw AS cw, v.unp AS unp, differs FROM k0),
    dd AS (SELECT fh AS h, wei, okf, cw, unp, differs FROM k WHERE fh IS NOT NULL UNION ALL SELECT th, wei, okf, cw, unp, differs FROM k WHERE th IS NOT NULL),
    ar AS (SELECT h, COUNT(*) AS raw_unf, COUNT(*) FILTER (WHERE okf) AS raw_flo, SUM(wei) AS wei_raw_unf,
                  COALESCE(SUM(wei) FILTER (WHERE okf), 0) AS wei_raw_flo, COUNT(*) FILTER (WHERE cw) AS raw_cw, COUNT(*) FILTER (WHERE unp) AS raw_unp
           FROM raw GROUP BY h),
    ad AS (SELECT h, COUNT(*) AS dd_unf, COUNT(*) FILTER (WHERE okf) AS dd_flo, SUM(wei) AS wei_dd_unf,
                  COALESCE(SUM(wei) FILTER (WHERE okf), 0) AS wei_dd_flo, COUNT(*) FILTER (WHERE cw) AS dd_cw, COUNT(*) FILTER (WHERE unp) AS dd_unp,
                  COUNT(*) FILTER (WHERE differs) AS keys_differ
           FROM dd GROUP BY h)
    -- FULL JOIN: a key whose copies name different senders or receivers keeps one of them, so an address can have
    -- raw legs in a month and no deduplicated one (the other side is NULL here and summed as 0 below)
    SELECT %d AS ym, COALESCE(ar.h, ad.h) AS h, ar.* EXCLUDE (h), ad.* EXCLUDE (h) FROM ar FULL OUTER JOIN ad ON ar.h = ad.h
  ) TO '%s' (FORMAT PARQUET, COMPRESSION ZSTD)", src, ym, q(paste0(dst, ".tmp"))))
  file.rename(paste0(dst, ".tmp"), dst)
  # the addresses that keys with differing copies touch, in ANY copy: the bound G2 allows on each
  dbExecute(con, sprintf("COPY (
    WITH r AS (SELECT k, CASE WHEN fnull THEN NULL ELSE fh END AS fh, CASE WHEN tnull THEN NULL ELSE th END AS th, wei FROM %s),
         dk AS (SELECT k, COUNT(*) AS m FROM r GROUP BY k
                HAVING (MIN(wei) <> MAX(wei)) OR (MIN(fh) IS DISTINCT FROM MAX(fh)) OR (MIN(th) IS DISTINCT FROM MAX(th))),
         sd AS (SELECT DISTINCT r.fh AS h, r.k, dk.m FROM r JOIN dk ON r.k = dk.k WHERE r.fh IS NOT NULL
                UNION SELECT DISTINCT r.th, r.k, dk.m FROM r JOIN dk ON r.k = dk.k WHERE r.th IS NOT NULL)
    SELECT h, COUNT(*) AS n_keys, SUM(m) AS m_sum FROM sd GROUP BY h
  ) TO '%s' (FORMAT PARQUET)", src, q(paste0(dtt, ".tmp"))))
  file.rename(paste0(dtt, ".tmp"), dtt)
  stamp(sprintf("ym %d aggregated", ym))
}
PG <- file.path(PD, "p_*.parquet"); TG <- file.path(PD, "t_*.parquet")

# ---- [3] the full-population file ------------------------------------------------------------------------------
stamp("[3] the full-population aggregate ...")
F_ACT <- file.path(OUT, "wallet_activity_dedup_full.parquet")
dbExecute(con, sprintf("COPY (
  WITH a AS (SELECT h, COALESCE(SUM(raw_unf), 0) AS raw_unf, COALESCE(SUM(raw_flo), 0) AS raw_flo, COALESCE(SUM(wei_raw_unf), 0) AS wei_raw_unf,
                    COALESCE(SUM(wei_raw_flo), 0) AS wei_raw_flo, COALESCE(SUM(raw_cw), 0) AS raw_cw, COALESCE(SUM(raw_unp), 0) AS raw_unp,
                    COALESCE(SUM(dd_unf), 0) AS dd_unf, COALESCE(SUM(dd_flo), 0) AS dd_flo, COALESCE(SUM(wei_dd_unf), 0) AS wei_dd_unf,
                    COALESCE(SUM(wei_dd_flo), 0) AS wei_dd_flo, COALESCE(SUM(dd_cw), 0) AS dd_cw, COALESCE(SUM(dd_unp), 0) AS dd_unp,
                    COALESCE(SUM(keys_differ), 0) AS keys_differ
             FROM read_parquet('%s') GROUP BY h),
       t AS (SELECT h, SUM(n_keys) AS n_keys, SUM(m_sum) AS m_sum FROM read_parquet('%s') GROUP BY h)
  SELECT p.wallet, CAST(a.dd_unf AS BIGINT) AS tx_total_nodc, CAST(a.dd_flo AS BIGINT) AS tx_total_nodc_floor,
         a.wei_dd_unf AS wei_total_nodc, a.wei_dd_flo AS wei_total_nodc_floor, CAST(a.dd_cw AS BIGINT) AS legs_carried_wk,
         CAST(a.dd_unp AS BIGINT) AS legs_unpriced,
         CAST(a.raw_unf AS BIGINT) AS raw_tx_total_nodc, CAST(a.raw_flo AS BIGINT) AS raw_tx_total_nodc_floor,
         a.wei_raw_unf AS raw_wei_total_nodc, a.wei_raw_flo AS raw_wei_total_nodc_floor, CAST(a.raw_cw AS BIGINT) AS raw_legs_carried_wk,
         CAST(a.keys_differ AS BIGINT) AS keys_differ, CAST(COALESCE(t.n_keys, 0) AS BIGINT) AS keys_differ_touch,
         CAST(COALESCE(t.m_sum, 0) AS BIGINT) AS keys_differ_copies
  FROM a LEFT JOIN pop p ON p.h = a.h LEFT JOIN t ON t.h = a.h
) TO '%s' (FORMAT PARQUET, COMPRESSION ZSTD)", q(PG), q(TG), q(paste0(F_ACT, ".tmp"))))
file.rename(paste0(F_ACT, ".tmp"), F_ACT)
stamp("[3] written")
na_w <- dbGetQuery(con, sprintf("SELECT COUNT(*) AS n FROM read_parquet('%s') WHERE wallet IS NULL", q(F_ACT)))$n
say("aggregate: %s md5 %s | rows whose hash is no population address: %s", F_ACT, md5(F_ACT), f0(na_w))

# ---- GATES ----------------------------------------------------------------------------------------------------
say(""); say("=== G1: the raw counts ARE P1's file, address by address (%s addresses) ===", f0(pn))
G1 <- dbGetQuery(con, sprintf("
  SELECT COUNT(*) FILTER (WHERE d.wallet IS NULL) AS only_p1, COUNT(*) FILTER (WHERE r.wallet IS NULL) AS only_rerun,
         COUNT(*) FILTER (WHERE r.wallet IS NOT NULL AND d.wallet IS NOT NULL AND r.tx_total_nodc <> d.raw_tx_total_nodc) AS bad_unf,
         COUNT(*) FILTER (WHERE r.wallet IS NOT NULL AND d.wallet IS NOT NULL AND r.tx_total_nodc_floor <> d.raw_tx_total_nodc_floor) AS bad_flo,
         COUNT(*) FILTER (WHERE r.wallet IS NOT NULL AND d.wallet IS NOT NULL AND
                          ABS(r.wei_total_nodc - d.raw_wei_total_nodc) > 1e-9 * GREATEST(ABS(r.wei_total_nodc), ABS(d.raw_wei_total_nodc), 1)) AS bad_wei,
         COUNT(*) FILTER (WHERE r.wallet IS NOT NULL AND d.wallet IS NOT NULL AND
                          ABS(r.wei_total_nodc_floor - d.raw_wei_total_nodc_floor) > 1e-9 * GREATEST(ABS(r.wei_total_nodc_floor), ABS(d.raw_wei_total_nodc_floor), 1)) AS bad_wei_flo,
         COUNT(*) FILTER (WHERE r.wallet IS NOT NULL AND d.wallet IS NOT NULL AND r.legs_carried_wk <> d.raw_legs_carried_wk) AS bad_cw
  FROM read_parquet('%s') r FULL OUTER JOIN read_parquet('%s') d ON r.wallet = d.wallet", q(RP), q(F_ACT)))
g1 <- c("addresses in P1's file only" = G1$only_p1, "addresses in the rerun only" = G1$only_rerun + na_w,
        "tx_total_nodc differs" = G1$bad_unf, "tx_total_nodc_floor differs" = G1$bad_flo, "wei_total_nodc outside 1e-9" = G1$bad_wei,
        "wei_total_nodc_floor outside 1e-9" = G1$bad_wei_flo, "legs_carried_wk differs" = G1$bad_cw)
for (k in names(g1)) say("  %-40s %14s  %s", k, f0(g1[[k]]), if (g1[[k]] == 0) "ok" else "** FAIL")
GATE1 <- all(g1 == 0)

say(""); say("=== G2: the deduplicated counts are the probe's (the counts the rosters were certified on) ===")
P <- utils::read.csv(PC, stringsAsFactors = FALSE, colClasses = c(wallet = "character"))
duckdb_register(con, "probe", P[, c("wallet", "dd_unf", "dd_flo", "wei_dd_flo")], overwrite = TRUE)
# A key whose copies differ in sender, receiver or value keeps ONE copy; the probe kept any_value, this run the
# smallest. So a difference is allowed ONLY on an address such a key touches (in any copy), by at most 2 legs per
# key; every such address is listed. A difference anywhere else fails.
G2D <- dbGetQuery(con, sprintf("
  SELECT p.wallet, p.dd_unf, p.dd_flo, p.wei_dd_flo, d.tx_total_nodc, d.tx_total_nodc_floor, d.wei_total_nodc_floor,
         COALESCE(d.keys_differ_touch, 0) AS n_keys, (d.wallet IS NULL) AS missing
  FROM probe p LEFT JOIN read_parquet('%s') d ON d.wallet = lower(p.wallet)
  WHERE d.wallet IS NULL OR d.tx_total_nodc <> p.dd_unf OR d.tx_total_nodc_floor <> p.dd_flo
     OR ABS(d.wei_total_nodc_floor - p.wei_dd_flo) > 1e-9 * GREATEST(ABS(p.wei_dd_flo), 1)", q(F_ACT)))
expl <- !G2D$missing & G2D$n_keys > 0 & abs(G2D$tx_total_nodc - G2D$dd_unf) <= 2 * G2D$n_keys &
        abs(G2D$tx_total_nodc_floor - G2D$dd_flo) <= 2 * G2D$n_keys
say("  probe: %s md5 %s | %s addresses", PC, md5(PC), f0(nrow(P)))
say("  probe addresses missing from the rerun %s | addresses whose deduplicated counts differ %s, of them explained by keys whose copies differ %s",
    f0(sum(G2D$missing)), f0(nrow(G2D)), f0(sum(expl)))
if (nrow(G2D)) utils::write.csv(G2D, file.path(OUT, "p1_dedup_full_g2_residual.csv"), row.names = FALSE)
GATE2 <- all(expl)
say("  %s", if (GATE2) { if (nrow(G2D)) "ok -- every difference is on an address a key with differing copies touches (p1_dedup_full_g2_residual.csv)" else "ok" } else
    "** FAIL -- a difference no such key explains (p1_dedup_full_g2_residual.csv)")

# the ranking helper: P1's (metric DESC, address; sentinels dropped before the LIMIT)
sent_sql <- paste(sprintf("'%s'", SENT), collapse = ",")
top <- function(col, n, off = 0L, f = F_ACT) dbGetQuery(con, sprintf("SELECT wallet, %s AS metric FROM read_parquet('%s')
  WHERE wallet IS NOT NULL AND wallet NOT IN (%s) ORDER BY %s DESC, wallet LIMIT %d OFFSET %d", col, q(f), sent_sql, col, n, off))
say(""); say("=== G3: this ranking's rosters are the probe's (certified) ===")
rk <- function(v) { o <- order(-v, P$wallet, method = "radix"); P$wallet[o] }
pf <- rk(P$dd_flo); pu <- rk(P$dd_unf)
cmp3 <- list("final roster (floored, 1-N)" = list(top("tx_total_nodc_floor", RN)$wallet, pf[seq_len(RN)]),
             "unfloored roster (1-N)" = list(top("tx_total_nodc", RN)$wallet, pu[seq_len(RN)]),
             "floored band (N+1..BAND_HI)" = list(top("tx_total_nodc_floor", BH - RN, RN)$wallet, pf[(RN + 1):BH]),
             "unfloored band (N+1..BAND_HI)" = list(top("tx_total_nodc", BH - RN, RN)$wallet, pu[(RN + 1):BH]))
# membership is the claim (the rosters are sets); an order difference inside a set is reported, not failed
GATE3 <- TRUE
for (k in names(cmp3)) { a <- cmp3[[k]][[1]]; b <- cmp3[[k]][[2]]; s <- setequal(a, b); GATE3 <- GATE3 && s
  say("  %-34s %s", k, if (!s) sprintf("** DIFFERS (%d not in the probe's)", length(setdiff(a, b))) else
      if (identical(a, b)) "IDENTICAL, in order" else sprintf("same members; %d positions ordered differently (ties or the explained residual)", sum(a != b))) }

# ---- P1's report, deduplicated, and the selection statistics ----------------------------------------------------
tot <- dbGetQuery(con, sprintf("SELECT COUNT(*) AS wallets, SUM(tx_total_nodc) AS dd_unf, SUM(tx_total_nodc_floor) AS dd_flo,
    SUM(raw_tx_total_nodc) AS raw_unf, SUM(raw_tx_total_nodc_floor) AS raw_flo, SUM(legs_carried_wk) AS dd_cw, SUM(raw_legs_carried_wk) AS raw_cw,
    SUM(legs_unpriced) AS unp, SUM(wei_total_nodc) AS wei_dd, SUM(raw_wei_total_nodc) AS wei_raw, SUM(keys_differ) AS kd,
    COUNT(*) FILTER (WHERE keys_differ_touch > 0) AS n_touch
  FROM read_parquet('%s')", q(F_ACT)))
for (k in names(tot)) tot[[k]] <- as.numeric(tot[[k]])
say(""); say("=== the scan, deduplicated (P1's report: raw beside it) ===")
say("  %-38s %18s %18s %9s", "", "raw (P1)", "deduplicated", "removed")
pr <- function(lab, r, d) say("  %-38s %18s %18s %8.3f%%", lab, f0(r), f0(d), 100 * (1 - d / r))
say("  %-38s %18s %18s", "distinct addresses", f0(pn), f0(tot$wallets))
pr("legs, no delegatecall (both sides)", tot$raw_unf, tot$dd_unf)
pr("legs surviving the $1 floor", tot$raw_flo, tot$dd_flo)
pr("legs in a CARRIED (edge) week", tot$raw_cw, tot$dd_cw)
pr("Ether moved, both sides (ETH)", tot$wei_raw / 1e18, tot$wei_dd / 1e18)
say("  legs in an unpriced week: %s (must be 0) | addresses touched by a key whose copies differ in sender, receiver or value: %s",
    f0(tot$unp), f0(tot$n_touch))
if (tot$unp > 0) { say("REFUSED: legs in an unpriced week"); finish(1) }
say(""); say("=== sentinels under the deduplicated ranking (P1 drops them before the LIMIT) ===")
# ranks by COUNTING, not a window over 182M rows (that window was what killed job 12725263)
sr <- dbGetQuery(con, sprintf("SELECT wallet, tx_total_nodc_floor AS metric, raw_tx_total_nodc_floor AS raw_metric FROM read_parquet('%s')
  WHERE wallet IN (%s)", q(F_ACT), sent_sql))
for (i in seq_len(nrow(sr))) {
  rnk <- 1 + dbGetQuery(con, sprintf("SELECT COUNT(*) AS n FROM read_parquet('%s') WHERE wallet IS NOT NULL AND
    (tx_total_nodc_floor > %.0f OR (tx_total_nodc_floor = %.0f AND wallet < '%s'))", q(F_ACT), sr$metric[i], sr$metric[i], sr$wallet[i]))$n
  say("  %s  rank %s (metric %s; raw %s)", sr$wallet[i], f0(rnk), f0(sr$metric[i]), f0(sr$raw_metric[i]))
}
fin <- top("tx_total_nodc_floor", RN); unf <- top("tx_total_nodc", RN)
say(""); say("=== the final roster under deduplication ===")
say("  metric range %s .. %s (raw: %s .. %s)", f0(min(fin$metric)), f0(max(fin$metric)),
    f0(min(top("raw_tx_total_nodc_floor", RN)$metric)), f0(max(top("raw_tx_total_nodc_floor", RN)$metric)))
raw_fin <- top("raw_tx_total_nodc_floor", RN)$wallet
say("  against the raw ranking's top %d (the adopted roster): kept %d | entering %d | leaving %d", RN,
    length(intersect(fin$wallet, raw_fin)), length(setdiff(fin$wallet, raw_fin)), length(setdiff(raw_fin, fin$wallet)))
say("  what the floor moves (deduplicated): kept from the unfloored top %d %d | entrants %d | leavers %d", RN,
    length(intersect(fin$wallet, unf$wallet)), length(setdiff(fin$wallet, unf$wallet)), length(setdiff(unf$wallet, fin$wallet)))
# selection statistics: shares of all floored leg-sides held by the top N, raw and deduplicated (placeholders apart)
share <- function(col, n) { s <- sum(as.numeric(top(col, n)$metric)); tt <- dbGetQuery(con, sprintf(
  "SELECT SUM(%s)::DOUBLE AS t FROM read_parquet('%s') WHERE wallet IS NOT NULL AND wallet NOT IN (%s)", col, q(F_ACT), sent_sql))$t; s / tt }
say(""); say("=== selection statistics (floored legs, both sides, placeholders apart) ===")
say("  %-34s %12s %14s", "", "raw", "deduplicated")
for (n in c(RN, BH)) say("  share held by the top %-11s %11.4f%% %13.4f%%", f0(n), 100 * share("raw_tx_total_nodc_floor", n), 100 * share("tx_total_nodc_floor", n))
say("  metric at rank %-19s %12s %14s", f0(RN), f0(utils::tail(top("raw_tx_total_nodc_floor", RN)$metric, 1)), f0(utils::tail(fin$metric, 1)))
say("  metric at rank %-19s %12s %14s", f0(BH), f0(utils::tail(top("raw_tx_total_nodc_floor", 1, BH - 1L)$metric, 1)),
    f0(utils::tail(top("tx_total_nodc_floor", 1, BH - 1L)$metric, 1)))
say("  (the full concentration curve and the 90%%-holders count: concentration_final.R on this file)")
Y <- dbGetQuery(con, sprintf("SELECT ym // 100 AS yr, COALESCE(SUM(raw_unf), 0) AS raw_unf, COALESCE(SUM(dd_unf), 0) AS dd_unf, COALESCE(SUM(raw_flo), 0) AS raw_flo,
         COALESCE(SUM(dd_flo), 0) AS dd_flo
  FROM read_parquet('%s') GROUP BY 1 ORDER BY 1", q(PG)))
for (k in names(Y)) Y[[k]] <- as.numeric(Y[[k]])
say(""); say("  %-6s %16s %16s %9s %16s %16s %9s", "year", "legs raw", "dedup", "removed", "floored raw", "dedup", "removed")
for (i in seq_len(nrow(Y))) with(Y[i, ], say("  %-6d %16s %16s %8.3f%% %16s %16s %8.3f%%", yr, f0(raw_unf), f0(dd_unf), 100 * (1 - dd_unf / raw_unf),
                                             f0(raw_flo), f0(dd_flo), 100 * (1 - dd_flo / raw_flo)))
utils::write.csv(Y, file.path(OUT, "p1_dedup_full_by_year.csv"), row.names = FALSE)
utils::write.csv(data.frame(rank = seq_len(nrow(fin)), address = fin$wallet, metric = fin$metric), file.path(OUT, "p1_roster_dedup_full.csv"), row.names = FALSE)
# the rds twin, P1's layout (concentration_final.R and every roster reader take $wallet)
saveRDS(data.frame(wallet = fin$wallet, address = fin$wallet, metric = fin$metric, rank = seq_len(nrow(fin)), stringsAsFactors = FALSE),
        file.path(OUT, "p1_roster_dedup_full.rds"))
say(""); say("=== provenance ===")
for (f in c(F_ACT, file.path(OUT, "p1_roster_dedup_full.csv"), file.path(OUT, "p1_roster_dedup_full.rds"), file.path(OUT, "p1_dedup_full_by_year.csv")))
  say("  %-36s %s", basename(f), md5(f))
GATE <- GATE1 && GATE2 && GATE3
say(""); say(if (GATE) "ALL GATES PASSED -- the raw counts are P1's, the deduplicated counts the probe's, the rosters the certified ones" else
             "GATE(S) FAILED -- read G1-G3 above before using wallet_activity_dedup_full.parquet")
finish(if (GATE) 0 else 1)
