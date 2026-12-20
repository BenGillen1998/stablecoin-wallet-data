#!/usr/bin/env Rscript
# ============================================================
# dc6_population_pass.R -- the six delegatecall counts of appendix A.2 ON THE DEDUPLICATED TRACES (Chat's note of
# 2026-10-09, per Ben): the population pass behind #1, #2, #5 and #6. (#3 and #4 are p5d_dc_quickpass.R, unchanged,
# on the deduplicated trace copy and the v26 panel: job_dc6_p5d_dd.sh.) No quantity written here enters any other
# table, stream or fit.
#
# WHY A NEW PASS. The with-frames ranking needs every address's frame legs. The deduplicated trace copy
# (trace_dedup_scoped, set md5 5f34de8d) keeps delegatecall rows, but only rows touching its 32,615 scope addresses,
# which the NO-frames ranking chose; and the population-wide P1 rerun (p1_dedup_full.R) dropped the frames in its
# stage. So this is one more pass over eth/trace with the frames KEPT and flagged, deduplicated exactly as P1's rerun
# deduplicated -- key md5 of (tx_hash, trace_address), rewards keyed apart, the kept copy the smallest (sender hash,
# receiver hash, wei, floor flag, carried flag, unpriced flag) -- within the frames and within the non-frames
# separately, so the non-frame half IS P1's deduplicated data (G3) -- over the WIDENED population: every address with
# a value-bearing leg, frames included (July's audit file), not only P1's addresses.
#
# TWO DEFINITIONS, both emitted. The printed 143 and 117 were read with the AUDIT's ranking (delegatecall_rerank.R:
# unfloored, every address); Chat's note describes #1 with P1's ($1 floor, the filtered roster p1_roster_dedup).
#   audit: legs unfloored, both sides, value > 0, [2020, 2025), every address (no sentinel dropped), count DESC, address;
#   P1   : the same legs >= $1 at the week's price (P1's price file), sentinels dropped; the no-frames top 1,000 is the
#          adopted roster (roster_final on the raw counts, p1_roster_dedup deduplicated -- G7).
# #5 / #6 count ROWS with a roster address at either end (a row once), check_is_contract.R [1b]'s unit.
#
# [0] the population, hashed (64-bit); no two addresses may share a hash.
# [1] the stage: every value-bearing row in [2020-01-01, 2025-01-01): ym, key md5, sender / receiver hash, wei, week,
#     dc (call type 'delegatecall'; a NULL call type is not a frame, as both audits read it). STAGE_DIR; _STAGE_DONE
#     is reused on a resubmit.
# [2] month by month, per address and side: raw and deduplicated legs and wei, frames and non-frames, unfloored and
#     floored; and per month the rows, keys and mixed keys (copies on both sides of the frame flag).
# [3] wallet_activity_dc6.parquet, one row per address.
# [4] GATES, every one before a number is written:
#     G1 raw non-frame legs = P1's wallet_activity_final.parquet, every address (counts exactly, wei 1e-9 relative);
#     G2 raw legs with and without frames = July's audit file, every address, and nothing on one side only;
#     G3 deduplicated non-frame legs = P1's rerun (wallet_activity_dedup_full.parquet), every address;
#     G4 the original roster's legs = July's delegatecall_phantom_share.csv, address by address;
#     G5 the audit's top-500/1,000/2,000 membership changes = July's rerank_membership_changes.csv (sets, counts, ranks);
#     G6 [5]'s raw rows touching wallet_roles.csv = July's trace_calltype_breakdown.csv;
#     G7 P1's no-frames top 1,000 on the raw / deduplicated counts = roster_final / p1_roster_dedup.
# [5] a second pass over the stage: rows touching each roster, raw and deduplicated, by the frame flag, unfloored and
#     floored.
# EMITS (OUT_DIR_P) dc6_counts.csv, dc6_replaced.csv, dc6_roster_rows.csv, dc6_month_keys.csv, wallet_activity_dc6.parquet,
#       dc6_population_report.txt (its last line "ALL GATES PASSED ..." or "GATE(S) FAILED ...").
#
#   ETH_DIR POP_PARQUET P1_PARQUET P1DD_PARQUET BASIC_INFO_RDS ROLES_CSV PHANTOM_CSV MEMBERSHIP_CSV CALLTYPE_CSV
#   ROSTER_FINAL ROSTER_DD SCOPE_CSV PRICE_CSV PRICE_LIB STAGE_DIR OUT_DIR_P [ROSTER_N=1000 G5_K=500,1000,2000
#   DUCK_TMP DUCK_MEM DUCK_THREADS] Rscript dc6_population_pass.R
# ============================================================
suppressMessages({ library(DBI); library(duckdb) })
e <- function(k) { v <- Sys.getenv(k); if (!nzchar(v)) stop(k, " is not set"); v }
ETH <- e("ETH_DIR"); POP <- e("POP_PARQUET"); P1F <- e("P1_PARQUET"); P1D <- e("P1DD_PARQUET")
BI <- e("BASIC_INFO_RDS"); ROLES <- e("ROLES_CSV"); PHC <- e("PHANTOM_CSV"); MEMC <- e("MEMBERSHIP_CSV"); CTC <- e("CALLTYPE_CSV")
RFF <- e("ROSTER_FINAL"); RDF <- e("ROSTER_DD"); SCF <- e("SCOPE_CSV")
STG <- sub("/+$", "", e("STAGE_DIR")); OUT <- sub("/+$", "", e("OUT_DIR_P"))
RN <- as.integer(if (nzchar(Sys.getenv("ROSTER_N"))) Sys.getenv("ROSTER_N") else "1000")
G5K <- as.integer(strsplit(if (nzchar(Sys.getenv("G5_K"))) Sys.getenv("G5_K") else "500,1000,2000", ",")[[1]])   # July's three cut-offs
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
L <- character(0); say <- function(fmt, ...) { s <- sprintf(fmt, ...); cat(s, "\n"); L <<- c(L, s) }
stamp <- function(m) cat(sprintf("[%s] %s\n", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), m))
md5 <- function(f) unname(tools::md5sum(f))
q <- function(s) gsub("'", "''", s)
f0 <- function(x) formatC(as.numeric(x), format = "f", digits = 0, big.mark = ",")
REPORT <- file.path(OUT, "dc6_population_report.txt")
finish <- function(status) { writeLines(L, REPORT); quit(save = "no", status = status) }
WIN_LO <- "2020-01-01"; WIN_HI <- "2025-01-01"
SENT <- c("0x0000000000000000000000000000000000000000", "0x000000000000000000000000000000000000dead")
sent_sql <- paste(sprintf("'%s'", SENT), collapse = ",")
con <- dbConnect(duckdb::duckdb()); on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)
if (nzchar(Sys.getenv("DUCK_TMP"))) dbExecute(con, sprintf("PRAGMA temp_directory='%s';", q(Sys.getenv("DUCK_TMP"))))
if (nzchar(Sys.getenv("DUCK_MEM"))) dbExecute(con, sprintf("PRAGMA memory_limit='%s';", Sys.getenv("DUCK_MEM")))
if (nzchar(Sys.getenv("DUCK_THREADS"))) dbExecute(con, sprintf("PRAGMA threads=%d;", as.integer(Sys.getenv("DUCK_THREADS"))))
dbExecute(con, "PRAGMA preserve_insertion_order=false;")
say("dc6_population_pass.R | %s | slurm job %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), Sys.getenv("SLURM_JOB_ID", "n/a"))
for (s in c("dc6_population_pass.R", Sys.getenv("PRICE_LIB"))) if (file.exists(s)) say("script : %s md5 %s", s, md5(s))
say("(the balance rule \"M <= 1e-6 at $0 OR $1\" and the panel's fits do not enter: this counts trace legs and ranks addresses.)")
say("window [%s, %s) | floor $1 (P1's) | top %s", WIN_LO, WIN_HI, f0(RN))
RAW_GLOB <- file.path(ETH, "trace", "*.parquet")
tf <- Sys.glob(RAW_GLOB); if (!length(tf)) stop("no trace files at ", RAW_GLOB)
sch <- dbGetQuery(con, sprintf("DESCRIBE SELECT * FROM read_parquet('%s')", q(tf[1])))
if (!"call_type" %in% sch$column_name) stop("the trace extract has no call_type column")
say("extract: %s (%d files)", RAW_GLOB, length(tf))
for (f in c(P1F, P1D, BI, ROLES, PHC, MEMC, CTC, RFF, RDF, SCF)) say("input  : %s md5 %s", f, md5(f))

# ---- [0] the population ----------------------------------------------------------------------------------------
say("population: %s md5 %s (July's audit file: every address with a value-bearing leg, frames included)", POP, md5(POP))
dbExecute(con, sprintf("CREATE OR REPLACE TEMP TABLE pop AS SELECT wallet, hash(wallet) AS h FROM read_parquet('%s') WHERE wallet IS NOT NULL", q(POP)))
pn <- dbGetQuery(con, "SELECT COUNT(*) AS n FROM pop")$n
coll <- dbGetQuery(con, "SELECT COUNT(*) AS n FROM (SELECT h FROM pop GROUP BY h HAVING COUNT(*) > 1)")$n
say("  %s addresses | address-hash collisions %s", f0(pn), f0(coll))
if (coll > 0) { say("REFUSED: two addresses share a 64-bit hash -- per-address sums would merge them"); finish(1) }

source(e("PRICE_LIB"))
pw <- load_weekly_price(e("PRICE_CSV"), WIN_LO, WIN_HI, floor_usd = 1, stamp = function(fmt, ...) say(fmt, ...))
duckdb_register(con, "price_tbl", pw[, c("week", "px", "wei_min", "carried")], overwrite = TRUE)

# ---- [1] the stage -----------------------------------------------------------------------------------------------
# NULL is spelled <N>, which no trace address, type or hash can be, so a NULL never meets an empty string (P1's key)
KEYTXT <- "CASE WHEN tx_hash IS NULL
    THEN 'reward|' || CAST(block_number AS VARCHAR) || '|' || COALESCE(trace_type, '<N>') || '|' || COALESCE(reward_type, '<N>') || '|' ||
         COALESCE(to_address, '<N>') || '|' || CAST(value_wei AS VARCHAR) || '|' || COALESCE(trace_address, '<N>')
    ELSE tx_hash || '|' || COALESCE(trace_address, '<N>') END"
MK <- file.path(STG, "_STAGE_DONE")
if (!file.exists(MK)) {
  if (dir.exists(STG)) unlink(STG, recursive = TRUE); dir.create(STG, recursive = TRUE)
  invisible(tryCatch(dbExecute(con, "SET partitioned_write_flush_threshold = 131072;"), error = function(e) NULL))
  stamp("[1] one pass over the traces, frames kept and flagged, into a month-partitioned stage ...")
  dbExecute(con, sprintf("
  COPY (
    SELECT CAST(strftime(block_timestamp, '%%Y%%m') AS INTEGER) AS ym,
           md5_number(%s) AS k,
           hash(lower(from_address)) AS fh, lower(from_address) IS NULL AS fnull,
           hash(lower(to_address)) AS th, lower(to_address) IS NULL AS tnull,
           CAST(try_cast(value_wei AS DECIMAL(38,0)) AS DOUBLE) AS wei,
           CAST(DATE_TRUNC('week', CAST(block_timestamp AS TIMESTAMP)) AS DATE) AS week,
           (COALESCE(lower(CAST(call_type AS VARCHAR)), '') = 'delegatecall') AS dc
    FROM read_parquet('%s')
    WHERE COALESCE(try_cast(value_wei AS DECIMAL(38,0)), 0) > 0
      AND block_timestamp >= TIMESTAMP '%s' AND block_timestamp < TIMESTAMP '%s'
  ) TO '%s' (FORMAT PARQUET, PARTITION_BY (ym), COMPRESSION ZSTD)", KEYTXT, q(RAW_GLOB), WIN_LO, WIN_HI, q(STG)))
  writeLines("done", MK)
  stamp("[1] stage written")
} else stamp(sprintf("[1] stage exists at %s -- reusing it", STG))
parts <- sort(Sys.glob(file.path(STG, "ym=*")))
say("stage  : %d month partitions", length(parts))
srcq <- function(p) sprintf("read_parquet('%s', hive_partitioning = false)", q(file.path(p, "*.parquet")))
# the rows, priced, with P1's kept-copy rule (the struct's field order is P1's: the same copy wins)
RQ <- function(src) sprintf("SELECT s.k, s.dc, CASE WHEN s.fnull THEN NULL ELSE s.fh END AS fh, CASE WHEN s.tnull THEN NULL ELSE s.th END AS th,
         s.wei, (s.wei >= pr.wei_min) AS okf, COALESCE(pr.carried, FALSE) AS cw, (pr.week IS NULL) AS unp
  FROM %s s LEFT JOIN price_tbl pr ON pr.week = s.week", src)
KQ <- "SELECT k, dc, min(struct_pack(fh := fh, th := th, wei := wei, okf := okf, cw := cw, unp := unp)) AS v FROM r GROUP BY k, dc"

# ---- [2] month by month ------------------------------------------------------------------------------------------
agg <- function(p) paste(sprintf(c("COUNT(*) FILTER (WHERE NOT dc) AS %snodc_unf", "COUNT(*) FILTER (WHERE dc) AS %sdc_unf",
  "COUNT(*) FILTER (WHERE NOT dc AND okf) AS %snodc_flo", "COUNT(*) FILTER (WHERE dc AND okf) AS %sdc_flo",
  "COALESCE(SUM(wei) FILTER (WHERE NOT dc), 0) AS %swei_nodc_unf", "COALESCE(SUM(wei) FILTER (WHERE dc), 0) AS %swei_dc_unf",
  "COALESCE(SUM(wei) FILTER (WHERE NOT dc AND okf), 0) AS %swei_nodc_flo", "COALESCE(SUM(wei) FILTER (WHERE dc AND okf), 0) AS %swei_dc_flo",
  "COUNT(*) FILTER (WHERE unp) AS %sunp"), p), collapse = ", ")
COLS <- c("nodc_unf", "dc_unf", "nodc_flo", "dc_flo", "wei_nodc_unf", "wei_dc_unf", "wei_nodc_flo", "wei_dc_flo", "unp")
PD <- file.path(STG, "_partials_dc6"); dir.create(PD, showWarnings = FALSE)
DIAG <- file.path(OUT, "dc6_month_keys.csv"); D <- if (file.exists(DIAG)) utils::read.csv(DIAG) else NULL
stamp("[2] month by month ...")
for (p in parts) {
  ym <- as.integer(sub("^ym=", "", basename(p)))
  dst <- file.path(PD, sprintf("p_%d.parquet", ym))
  if (file.exists(dst) && !is.null(D) && ym %in% D$ym) { stamp(sprintf("ym %d already aggregated -- skipping", ym)); next }
  dbExecute(con, sprintf("COPY (
    WITH r AS (%s), k0 AS (%s),
    kk AS (SELECT dc, v.fh AS fh, v.th AS th, v.wei AS wei, v.okf AS okf, v.unp AS unp FROM k0),
    raw AS (SELECT fh AS h, dc, wei, okf, unp FROM r WHERE fh IS NOT NULL UNION ALL SELECT th, dc, wei, okf, unp FROM r WHERE th IS NOT NULL),
    dd AS (SELECT fh AS h, dc, wei, okf, unp FROM kk WHERE fh IS NOT NULL UNION ALL SELECT th, dc, wei, okf, unp FROM kk WHERE th IS NOT NULL),
    ar AS (SELECT h, %s FROM raw GROUP BY h), ad AS (SELECT h, %s FROM dd GROUP BY h)
    -- FULL JOIN: a key whose copies name different senders or receivers keeps one of them (P1's rule)
    SELECT %d AS ym, COALESCE(ar.h, ad.h) AS h, ar.* EXCLUDE (h), ad.* EXCLUDE (h) FROM ar FULL OUTER JOIN ad ON ar.h = ad.h
  ) TO '%s' (FORMAT PARQUET, COMPRESSION ZSTD)", RQ(srcq(p)), KQ, agg("r_"), agg("d_"), ym, q(paste0(dst, ".tmp"))))
  x <- dbGetQuery(con, sprintf("WITH g AS (SELECT k, MIN(dc::INT) AS lo, MAX(dc::INT) AS hi, COUNT(*) FILTER (WHERE NOT dc) AS mn,
                                         COUNT(*) FILTER (WHERE dc) AS md FROM %s GROUP BY k)
    SELECT SUM(mn) AS rows_nodc, SUM(md) AS rows_dc, COUNT(*) FILTER (WHERE hi = 0) AS keys_nodc_only,
           COUNT(*) FILTER (WHERE lo = 1) AS keys_dc_only, COUNT(*) FILTER (WHERE lo <> hi) AS keys_mixed FROM g", srcq(p)))
  file.rename(paste0(dst, ".tmp"), dst)
  x$ym <- ym; for (k in names(x)) x[[k]] <- as.numeric(x[[k]])
  D <- rbind(D, x); utils::write.csv(D, DIAG, row.names = FALSE)
  stamp(sprintf("ym %d aggregated (%s rows, %s of them frames; %s mixed keys)", ym, f0(x$rows_nodc + x$rows_dc), f0(x$rows_dc), f0(x$keys_mixed)))
}
PG <- file.path(PD, "p_*.parquet")

# ---- [3] the per-address file ------------------------------------------------------------------------------------
F_ACT <- file.path(OUT, "wallet_activity_dc6.parquet")
stamp("[3] the per-address file ...")
sums <- paste(c(sprintf("COALESCE(SUM(r_%s), 0) AS raw_%s", COLS, COLS), sprintf("COALESCE(SUM(d_%s), 0) AS dd_%s", COLS, COLS)), collapse = ", ")
outc <- paste(vapply(c(paste0("raw_", COLS), paste0("dd_", COLS)), function(c)
  if (grepl("wei", c)) sprintf("a.%s", c) else sprintf("CAST(a.%s AS BIGINT) AS %s", c, c), ""), collapse = ", ")
dbExecute(con, sprintf("COPY (WITH a AS (SELECT h, %s FROM read_parquet('%s') GROUP BY h)
  SELECT p.wallet, %s FROM a LEFT JOIN pop p ON p.h = a.h) TO '%s' (FORMAT PARQUET, COMPRESSION ZSTD)", sums, q(PG), outc, q(paste0(F_ACT, ".tmp"))))
file.rename(paste0(F_ACT, ".tmp"), F_ACT)
FA <- sprintf("read_parquet('%s')", q(F_ACT))
na_w <- dbGetQuery(con, sprintf("SELECT COUNT(*) AS n FROM %s WHERE wallet IS NULL", FA))$n
tot <- dbGetQuery(con, sprintf("SELECT COUNT(*) AS n, SUM(raw_unp + dd_unp) AS unp, COUNT(*) FILTER (WHERE raw_nodc_unf = 0) AS dc_only FROM %s", FA))
MD5_ACT <- md5(F_ACT)
say("aggregate: %s md5 %s | %s addresses (%s with frame legs only) | rows whose hash is no population address %s | legs in an unpriced week %s",
    F_ACT, MD5_ACT, f0(tot$n), f0(tot$dc_only), f0(na_w), f0(tot$unp))
if (tot$unp > 0) { say("REFUSED: legs in an unpriced week"); finish(1) }
MK2 <- utils::read.csv(DIAG); MK2 <- MK2[order(MK2$ym), ]
say("  stage rows: %s, of them frames %s (%.3f%%) | keys with copies on both sides of the frame flag: %s",
    f0(sum(MK2$rows_nodc + MK2$rows_dc)), f0(sum(MK2$rows_dc)), 100 * sum(MK2$rows_dc) / sum(MK2$rows_nodc + MK2$rows_dc), f0(sum(MK2$keys_mixed)))
say("  keys: non-frame %s, frame %s (rows removed as copies: non-frame %.3f%%, frame %.3f%%)",
    f0(sum(MK2$keys_nodc_only) + sum(MK2$keys_mixed)), f0(sum(MK2$keys_dc_only) + sum(MK2$keys_mixed)),
    100 * (1 - (sum(MK2$keys_nodc_only) + sum(MK2$keys_mixed)) / sum(MK2$rows_nodc)),
    100 * (1 - (sum(MK2$keys_dc_only) + sum(MK2$keys_mixed)) / sum(MK2$rows_dc)))

# ---- [4] GATES -----------------------------------------------------------------------------------------------------
GT <- list()
gate <- function(id, title, checks) { say(""); say("=== %s: %s ===", id, title); okg <- TRUE
  for (k in names(checks)) { v <- checks[[k]]; okg <- okg && v == 0; say("  %-46s %14s  %s", k, f0(v), if (v == 0) "ok" else "** FAIL") }
  GT[[id]] <<- okg; okg }
relx <- function(a, b) sprintf("ABS((%s) - (%s)) > 1e-9 * GREATEST(ABS(%s), ABS(%s), 1)", a, b, a, b)
both <- "r.wallet IS NOT NULL AND d.wallet IS NOT NULL"
G1 <- dbGetQuery(con, sprintf("SELECT COUNT(*) FILTER (WHERE d.wallet IS NULL) AS a, COUNT(*) FILTER (WHERE r.wallet IS NULL) AS b,
    COUNT(*) FILTER (WHERE %s AND r.tx_total_nodc <> d.raw_nodc_unf) AS c, COUNT(*) FILTER (WHERE %s AND r.tx_total_nodc_floor <> d.raw_nodc_flo) AS d,
    COUNT(*) FILTER (WHERE %s AND %s) AS e, COUNT(*) FILTER (WHERE %s AND %s) AS f
  FROM read_parquet('%s') r FULL OUTER JOIN (SELECT * FROM %s WHERE raw_nodc_unf > 0) d ON r.wallet = d.wallet", both, both,
  both, relx("r.wei_total_nodc", "d.raw_wei_nodc_unf"), both, relx("r.wei_total_nodc_floor", "d.raw_wei_nodc_flo"), q(P1F), FA))
gate("G1", "raw non-frame legs = P1's wallet_activity_final.parquet, every address", list(
  "addresses in P1's file only" = G1$a, "addresses with non-frame legs here only" = G1$b, "tx_total_nodc differs" = G1$c,
  "tx_total_nodc_floor differs" = G1$d, "wei_total_nodc outside 1e-9" = G1$e, "wei_total_nodc_floor outside 1e-9" = G1$f))
G2 <- dbGetQuery(con, sprintf("SELECT COUNT(*) FILTER (WHERE d.wallet IS NULL) AS a, COUNT(*) FILTER (WHERE j.wallet IS NULL) AS b,
    COUNT(*) FILTER (WHERE j.wallet IS NOT NULL AND d.wallet IS NOT NULL AND j.tx_total_all <> d.raw_nodc_unf + d.raw_dc_unf) AS c,
    COUNT(*) FILTER (WHERE j.wallet IS NOT NULL AND d.wallet IS NOT NULL AND j.tx_total_nodc <> d.raw_nodc_unf) AS d,
    COUNT(*) FILTER (WHERE j.wallet IS NOT NULL AND d.wallet IS NOT NULL AND %s) AS e,
    COUNT(*) FILTER (WHERE j.wallet IS NOT NULL AND d.wallet IS NOT NULL AND %s) AS f
  FROM read_parquet('%s') j FULL OUTER JOIN %s d ON j.wallet = d.wallet",
  relx("j.wei_total_all", "d.raw_wei_nodc_unf + d.raw_wei_dc_unf"), relx("COALESCE(j.wei_total_nodc, 0)", "d.raw_wei_nodc_unf"), q(POP), FA))
gate("G2", "raw legs with and without frames = July's audit file (wallet_activity_nodelegate.parquet), every address", list(
  "addresses in July's file only" = G2$a, "addresses here only (or unmatched hashes)" = G2$b, "tx_total_all differs" = G2$c,
  "tx_total_nodc differs" = G2$d, "wei_total_all outside 1e-9" = G2$e, "wei_total_nodc outside 1e-9" = G2$f))
G3 <- dbGetQuery(con, sprintf("SELECT COUNT(*) FILTER (WHERE d.wallet IS NULL) AS a,
    COUNT(*) FILTER (WHERE r.wallet IS NULL AND d.dd_nodc_unf > 0) AS b,
    COUNT(*) FILTER (WHERE %s AND r.tx_total_nodc <> d.dd_nodc_unf) AS c, COUNT(*) FILTER (WHERE %s AND r.tx_total_nodc_floor <> d.dd_nodc_flo) AS d,
    COUNT(*) FILTER (WHERE %s AND %s) AS e, COUNT(*) FILTER (WHERE %s AND %s) AS f,
    COUNT(*) FILTER (WHERE %s AND r.raw_tx_total_nodc <> d.raw_nodc_unf) AS g
  FROM read_parquet('%s') r FULL OUTER JOIN %s d ON r.wallet = d.wallet", both, both, both, relx("r.wei_total_nodc", "d.dd_wei_nodc_unf"),
  both, relx("r.wei_total_nodc_floor", "d.dd_wei_nodc_flo"), both, q(P1D), FA))
gate("G3", "deduplicated non-frame legs = P1's rerun (wallet_activity_dedup_full.parquet), every address", list(
  "addresses in the rerun's file only" = G3$a, "deduplicated non-frame legs on an address it lacks" = G3$b, "tx_total_nodc differs" = G3$c,
  "tx_total_nodc_floor differs" = G3$d, "wei_total_nodc outside 1e-9" = G3$e, "wei_total_nodc_floor outside 1e-9" = G3$f,
  "raw_tx_total_nodc differs" = G3$g))

bi <- readRDS(BI); orig <- tolower(as.character(bi$wallet)); orig <- sort(unique(orig[!is.na(orig) & grepl("^0x[0-9a-f]{40}$", orig)]))
roles <- utils::read.csv(ROLES, stringsAsFactors = FALSE, colClasses = "character"); rw <- sort(unique(tolower(roles$wallet)))
say(""); say("the original roster: basic_info %d valid addresses | wallet_roles.csv %d | the same set: %s", length(orig), length(rw), identical(orig, rw))
PH <- utils::read.csv(PHC, stringsAsFactors = FALSE, colClasses = c(wallet = "character"))
duckdb_register(con, "ph", PH[, c("wallet", "legs_all", "legs_dc", "eth_all", "eth_dc")], overwrite = TRUE)
G4 <- dbGetQuery(con, sprintf("SELECT COUNT(*) FILTER (WHERE d.wallet IS NULL) AS a,
    COUNT(*) FILTER (WHERE d.wallet IS NOT NULL AND (p.legs_all <> d.raw_nodc_unf + d.raw_dc_unf OR p.legs_dc <> d.raw_dc_unf)) AS b,
    COUNT(*) FILTER (WHERE d.wallet IS NOT NULL AND (%s OR %s)) AS c
  FROM ph p LEFT JOIN %s d ON d.wallet = p.wallet", relx("p.eth_all", "(d.raw_wei_nodc_unf + d.raw_wei_dc_unf) / 1e18"),
  relx("p.eth_dc", "d.raw_wei_dc_unf / 1e18"), FA))
gate("G4", sprintf("the original roster's legs = July's delegatecall_phantom_share.csv (%d addresses)", nrow(PH)), list(
  "addresses missing here" = G4$a, "legs_all or legs_dc differs" = G4$b, "eth_all or eth_dc outside 1e-9" = G4$c))

# the rankings: top-N by a metric, ties to the smaller address; and exact ranks of a few addresses, by counting
topn <- function(expr, n = RN, sent = FALSE) dbGetQuery(con, sprintf("SELECT wallet, (%s) AS m FROM %s WHERE wallet IS NOT NULL%s
  ORDER BY m DESC, wallet LIMIT %d", expr, FA, if (sent) sprintf(" AND wallet NOT IN (%s)", sent_sql) else "", n))
rank_of <- function(w, expr, sent = FALSE) {
  duckdb_register(con, "sel", data.frame(wallet = unique(w), stringsAsFactors = FALSE), overwrite = TRUE)
  wh <- if (sent) sprintf(" AND wallet NOT IN (%s)", sent_sql) else ""
  r <- dbGetQuery(con, sprintf("WITH a AS (SELECT wallet, (%s) AS v FROM %s WHERE wallet IS NOT NULL%s),
      s AS (SELECT a.wallet, a.v FROM a JOIN sel USING (wallet)),
      h AS (SELECT v, COUNT(*) AS n FROM a GROUP BY v),
      c AS (SELECT v, COALESCE(SUM(n) OVER (ORDER BY v DESC ROWS BETWEEN UNBOUNDED PRECEDING AND 1 PRECEDING), 0) AS above FROM h),
      t AS (SELECT s.wallet, COUNT(a.wallet) AS tie FROM s LEFT JOIN a ON a.v = s.v AND a.wallet < s.wallet GROUP BY s.wallet)
    SELECT s.wallet, s.v, CAST(c.above + t.tie + 1 AS BIGINT) AS rank FROM s JOIN c ON c.v = s.v JOIN t ON t.wallet = s.wallet", expr, FA, wh))
  r$rank[match(w, r$wallet)] }
EX <- list(raw_all = "raw_nodc_unf + raw_dc_unf", raw_nodc = "raw_nodc_unf", dd_all = "dd_nodc_unf + dd_dc_unf", dd_nodc = "dd_nodc_unf",
           raw_all_flo = "raw_nodc_flo + raw_dc_flo", raw_nodc_flo = "raw_nodc_flo", dd_all_flo = "dd_nodc_flo + dd_dc_flo", dd_nodc_flo = "dd_nodc_flo")

say(""); say("=== G5: the audit's membership changes, recomputed = July's rerank_membership_changes.csv ===")
MEM <- utils::read.csv(MEMC, stringsAsFactors = FALSE, colClasses = c(wallet = "character"))
T3 <- list(all = topn(EX$raw_all, max(G5K)), nodc = topn(EX$raw_nodc, max(G5K)))
g5 <- c(sets = 0, counts = 0, ranks = 0)
for (K in G5K) {
  a <- T3$all$wallet[seq_len(K)]; b <- T3$nodc$wallet[seq_len(K)]
  lv <- setdiff(a, b); en <- setdiff(b, a)
  lv0 <- MEM$wallet[MEM$K == K & MEM$direction == "leaves"]; en0 <- MEM$wallet[MEM$K == K & MEM$direction == "enters"]
  okK <- setequal(lv, lv0) && setequal(en, en0); g5["sets"] <- g5["sets"] + !okK
  say("  top-%-5d overlap %d | leave %d (July %d) | enter %d (July %d) | %s", K, length(intersect(a, b)), length(lv), length(lv0),
      length(en), length(en0), if (okK) "the same addresses" else "** DIFFERENT addresses")
}
mm <- dbGetQuery(con, sprintf("SELECT wallet, raw_nodc_unf + raw_dc_unf AS tx_total_all, raw_nodc_unf AS tx_total_nodc FROM %s WHERE wallet IN (%s)",
  FA, paste(sprintf("'%s'", unique(MEM$wallet)), collapse = ",")))
i <- match(MEM$wallet, mm$wallet)
g5["counts"] <- sum(is.na(i) | MEM$tx_total_all != mm$tx_total_all[i] | MEM$tx_total_nodc != mm$tx_total_nodc[i])
ra <- rank_of(MEM$wallet, EX$raw_all); rn <- rank_of(MEM$wallet, EX$raw_nodc)
g5["ranks"] <- sum(is.na(ra) | is.na(rn) | MEM$rank_all != ra | MEM$rank_nodc != rn)
say("  July's %d rows: counts that differ %s | ranks that differ %s (ranks by counting, over every address)", nrow(MEM), f0(g5["counts"]), f0(g5["ranks"]))
GT$G5 <- all(g5 == 0); say("  %s", if (GT$G5) "ok" else "** FAIL")

say(""); say("=== G7: P1's no-frames top %s = the adopted rosters ===", f0(RN))
rd_roster <- function(f) { x <- if (grepl("\\.rds$", f)) readRDS(f) else utils::read.csv(f, stringsAsFactors = FALSE, colClasses = "character")
  tolower(as.character(if ("wallet" %in% names(x)) x$wallet else x$address)) }
RF <- rd_roster(RFF); RDD <- rd_roster(RDF)
PN_raw <- topn(EX$raw_nodc_flo, sent = TRUE)$wallet; PN_dd <- topn(EX$dd_nodc_flo, sent = TRUE)$wallet
g7 <- c("raw counts: addresses not in roster_final" = length(setdiff(PN_raw, RF)), "deduplicated counts: addresses not in p1_roster_dedup" = length(setdiff(PN_dd, RDD)))
for (k in names(g7)) say("  %-56s %6s  %s", k, f0(g7[[k]]), if (g7[[k]] == 0) "ok" else "** FAIL")
say("  (roster_final %d addresses, p1_roster_dedup %d)", length(RF), length(RDD))
GT$G7 <- all(g7 == 0) && length(RF) == RN && length(RDD) == RN

# ---- the rosters and the replaced addresses ---------------------------------------------------------------------
A_all <- topn(EX$raw_all)$wallet; A_n <- topn(EX$raw_nodc)$wallet; DA_all <- topn(EX$dd_all)$wallet; DA_n <- topn(EX$dd_nodc)$wallet
PA_all <- topn(EX$raw_all_flo, sent = TRUE)$wallet; PD_all <- topn(EX$dd_all_flo, sent = TRUE)$wallet
SC <- tolower(utils::read.csv(SCF, stringsAsFactors = FALSE, colClasses = "character")$wallet)
per <- function(w) dbGetQuery(con, sprintf("SELECT * FROM %s WHERE wallet IN (%s)", FA, paste(sprintf("'%s'", unique(w)), collapse = ",")))
RP <- list()
# the addresses in the with-frames top N and not in the no-frames one; legs and the frame share by the definition's own count
repl <- function(def, base, with, without, cnt_nodc, cnt_dc, ex_without, sent) {
  w <- setdiff(with, without)
  if (!length(w)) { d <- data.frame(definition = character(0), base = character(0), wallet = character(0), rank_with_frames = integer(0),
      rank_without_frames = numeric(0), legs_with_frames = numeric(0), legs_without_frames = numeric(0), frame_legs = numeric(0),
      frame_share = numeric(0), over_90pct = logical(0), in_original_roster = logical(0), in_trace_copy_scope = logical(0)); RP[[paste(def, base)]] <<- d; return(d) }
  x <- per(w); x <- x[match(w, x$wallet), ]
  share <- x[[cnt_dc]] / (x[[cnt_nodc]] + x[[cnt_dc]])
  d <- data.frame(definition = def, base = base, wallet = w, rank_with_frames = match(w, with), rank_without_frames = rank_of(w, ex_without, sent),
                  legs_with_frames = x[[cnt_nodc]] + x[[cnt_dc]], legs_without_frames = x[[cnt_nodc]], frame_legs = x[[cnt_dc]], frame_share = share,
                  over_90pct = share > 0.9, in_original_roster = w %in% orig, in_trace_copy_scope = w %in% SC, stringsAsFactors = FALSE)
  RP[[paste(def, base)]] <<- d; d }
r1 <- repl("audit", "raw", A_all, A_n, "raw_nodc_unf", "raw_dc_unf", EX$raw_nodc, FALSE)
r2 <- repl("audit", "deduplicated", DA_all, DA_n, "dd_nodc_unf", "dd_dc_unf", EX$dd_nodc, FALSE)
r3 <- repl("P1", "raw", PA_all, PN_raw, "raw_nodc_flo", "raw_dc_flo", EX$raw_nodc_flo, TRUE)
r4 <- repl("P1", "deduplicated", PD_all, PN_dd, "dd_nodc_flo", "dd_dc_flo", EX$dd_nodc_flo, TRUE)
utils::write.csv(do.call(rbind, RP), file.path(OUT, "dc6_replaced.csv"), row.names = FALSE)

# ---- [5] rows touching each roster ---------------------------------------------------------------------------------
ROS <- list(roles = rw, audit_raw = A_all, audit_dd = DA_all, p1_raw = PA_all, p1_dd = PD_all)
for (k in names(ROS)) { duckdb_register(con, paste0("rw_", k), data.frame(wallet = ROS[[k]], stringsAsFactors = FALSE), overwrite = TRUE)
  dbExecute(con, sprintf("CREATE OR REPLACE TEMP TABLE ro_%s AS SELECT DISTINCT hash(wallet) AS h FROM rw_%s", k, k)) }
flags <- paste(sprintf("(fh IN (SELECT h FROM ro_%s) OR th IN (SELECT h FROM ro_%s)) AS t_%s", names(ROS), names(ROS), names(ROS)), collapse = ", ")
sel <- paste(vapply(names(ROS), function(k) sprintf("COUNT(*) FILTER (WHERE t_%s) AS n_unf__%s, COALESCE(SUM(wei) FILTER (WHERE t_%s), 0) AS w_unf__%s,
  COUNT(*) FILTER (WHERE t_%s AND okf) AS n_flo__%s, COALESCE(SUM(wei) FILTER (WHERE t_%s AND okf), 0) AS w_flo__%s", k, k, k, k, k, k, k, k), ""), collapse = ", ")
RR <- NULL
stamp("[5] rows touching each roster, month by month ...")
for (p in parts) {
  ym <- as.integer(sub("^ym=", "", basename(p)))
  x <- dbGetQuery(con, sprintf("WITH r AS (%s), k0 AS (%s),
      x AS (SELECT 'raw' AS base, dc, fh, th, wei, okf FROM r UNION ALL SELECT 'deduplicated', dc, v.fh, v.th, v.wei, v.okf FROM k0),
      y AS (SELECT base, dc, wei, okf, %s FROM x)
    SELECT base, dc, %s FROM y GROUP BY base, dc", RQ(srcq(p)), KQ, flags, sel))
  x$ym <- ym; RR <- rbind(RR, x)
}
long <- do.call(rbind, lapply(names(ROS), function(k) do.call(rbind, lapply(c("unf", "flo"), function(f) {
  tmp <- data.frame(base = RR$base, dc = RR$dc, n = as.numeric(RR[[sprintf("n_%s__%s", f, k)]]), wei = as.numeric(RR[[sprintf("w_%s__%s", f, k)]]))
  a <- stats::aggregate(cbind(n, wei) ~ base + dc, data = tmp, FUN = sum)
  data.frame(roster = k, legs = if (f == "unf") "unfloored" else "floored at $1", a, stringsAsFactors = FALSE) }))))
long$eth <- long$wei / 1e18; long$wei <- NULL
utils::write.csv(long, file.path(OUT, "dc6_roster_rows.csv"), row.names = FALSE)
lk <- function(ro, base, dc, legs) { v <- long[long$roster == ro & long$base == base & long$dc == dc & long$legs == legs, ]; if (nrow(v) != 1L) stop("no row ", ro, base, dc, legs); v }
say(""); say("=== G6: [5]'s raw rows touching wallet_roles.csv = July's trace_calltype_breakdown.csv ===")
CT <- utils::read.csv(CTC, stringsAsFactors = FALSE)
c_dc <- CT[CT$call_type == "delegatecall", ]; c_nd <- CT[CT$call_type != "delegatecall", ]
y1 <- lk("roles", "raw", TRUE, "unfloored"); y0 <- lk("roles", "raw", FALSE, "unfloored")
g6 <- c("frame rows differ" = abs(y1$n - sum(c_dc$n_value_legs)), "non-frame rows (call + NULL) differ" = abs(y0$n - sum(c_nd$n_value_legs)),
        "frame Ether outside 1e-9" = as.numeric(abs(y1$eth - sum(c_dc$eth_sum)) > 1e-9 * abs(sum(c_dc$eth_sum))),
        "non-frame Ether outside 1e-9" = as.numeric(abs(y0$eth - sum(c_nd$eth_sum)) > 1e-9 * abs(sum(c_nd$eth_sum))))
say("  frame rows %s (July %s) | non-frame rows %s (July %s)", f0(y1$n), f0(sum(c_dc$n_value_legs)), f0(y0$n), f0(sum(c_nd$n_value_legs)))
for (k in names(g6)) say("  %-46s %14s  %s", k, f0(g6[[k]]), if (g6[[k]] == 0) "ok" else "** FAIL")
GT$G6 <- all(g6 == 0)

GATE <- all(unlist(GT))
if (!GATE) { say(""); say("GATE(S) FAILED (%s) -- no count is written; read the gates above", paste(names(GT)[!unlist(GT)], collapse = ", ")); finish(1) }

# ---- the counts --------------------------------------------------------------------------------------------------
C <- list()
add <- function(quantity, definition, base, roster, value, num = NA, den = NA, note = "")
  C[[length(C) + 1L]] <<- data.frame(quantity = quantity, definition = definition, base = base, roster = roster, value = value,
                                    numerator = num, denominator = den, note = note, stringsAsFactors = FALSE)
lv_orig <- intersect(r1$wallet, orig)
add("#1", "audit", "raw", "basic_info's valid addresses", length(lv_orig), note = "the printed definition: the audit's leavers within the original roster")
add("#1", "audit", "raw", "the recomputed with-frames top 1,000", nrow(r1), note = "the same definition on the recomputed roster (it holds one address basic_info does not)")
add("#1", "audit", "deduplicated", "the deduplicated with-frames top 1,000", nrow(r2))
add("#1", "P1", "raw", "P1's with-frames top 1,000 vs roster_final", nrow(r3))
add("#1", "P1", "deduplicated", "P1's with-frames top 1,000 vs p1_roster_dedup", nrow(r4))
add("#2", "audit", "raw", "basic_info's valid addresses", sum(r1$over_90pct[r1$wallet %in% orig]), note = "frame share of the address's unfloored legs > 90%")
add("#2", "audit", "raw", "the recomputed with-frames top 1,000", sum(r1$over_90pct))
add("#2", "audit", "deduplicated", "the deduplicated with-frames top 1,000", sum(r2$over_90pct))
add("#2", "P1", "raw", "P1's with-frames top 1,000 vs roster_final", sum(r3$over_90pct), note = "frame share of the address's floored legs > 90%")
add("#2", "P1", "deduplicated", "P1's with-frames top 1,000 vs p1_roster_dedup", sum(r4$over_90pct))
sh <- function(ro, base, legs, what) { a <- lk(ro, base, TRUE, legs); b <- lk(ro, base, FALSE, legs)
  if (what == "rows") c(a$n / (a$n + b$n), a$n, a$n + b$n) else c(a$eth / (a$eth + b$eth), a$eth, a$eth + b$eth) }
for (z in list(list("audit", "raw", "roles", "unfloored", "the original roster (wallet_roles.csv, 999)", "the printed definition"),
               list("audit", "raw", "audit_raw", "unfloored", "the recomputed with-frames top 1,000", ""),
               list("audit", "deduplicated", "roles", "unfloored", "the original roster (wallet_roles.csv, 999)", "the same roster, deduplicated rows"),
               list("audit", "deduplicated", "audit_dd", "unfloored", "the deduplicated with-frames top 1,000", ""),
               list("P1", "raw", "p1_raw", "floored at $1", "P1's with-frames top 1,000", "rows >= $1 at the week's price"),
               list("P1", "deduplicated", "p1_dd", "floored at $1", "P1's with-frames top 1,000, deduplicated counts", "rows >= $1 at the week's price"))) {
  s5 <- sh(z[[3]], z[[2]], z[[4]], "rows"); s6 <- sh(z[[3]], z[[2]], z[[4]], "eth")
  add("#5", z[[1]], z[[2]], z[[5]], s5[1], s5[2], s5[3], z[[6]]); add("#6", z[[1]], z[[2]], z[[5]], s6[1], s6[2], s6[3], z[[6]]) }
CC <- do.call(rbind, C)
utils::write.csv(CC, file.path(OUT, "dc6_counts.csv"), row.names = FALSE)

say(""); say("=== the counts (both definitions; the printed ones are the audit's) ===")
for (i in seq_len(nrow(CC))) say("  %-3s %-6s %-13s %-52s %s", CC$quantity[i], CC$definition[i], CC$base[i], CC$roster[i],
  if (CC$quantity[i] %in% c("#5", "#6")) sprintf("%.4f%%  (%s of %s)", 100 * CC$value[i], if (CC$quantity[i] == "#5") f0(CC$numerator[i]) else sprintf("%.2f ETH", CC$numerator[i]),
                                                 if (CC$quantity[i] == "#5") f0(CC$denominator[i]) else sprintf("%.2f ETH", CC$denominator[i])) else f0(CC$value[i]))
say(""); say("=== the frames and the deduplicated copy ===")
say("  population: %s addresses with a value-bearing leg, frames included; %s of them have frame legs only (P1's population has %s)",
    f0(tot$n), f0(tot$dc_only), f0(dbGetQuery(con, sprintf("SELECT COUNT(*) AS n FROM read_parquet('%s')", q(P1F)))$n))
for (z in list(list("the audit's deduplicated with-frames top 1,000", DA_all), list("P1's deduplicated with-frames top 1,000", PD_all),
               list("the audit's deduplicated replaced addresses (#1)", r2$wallet), list("P1's deduplicated replaced addresses (#1)", r4$wallet)))
  say("  %-50s %4d addresses, %4d outside the trace copy's %s-address scope", z[[1]], length(z[[2]]), sum(!z[[2]] %in% SC), f0(length(SC)))
say(""); say("=== provenance ===")
say("  %-30s %s", basename(F_ACT), MD5_ACT)
for (f in file.path(OUT, c("dc6_counts.csv", "dc6_replaced.csv", "dc6_roster_rows.csv", "dc6_month_keys.csv"))) say("  %-30s %s", basename(f), md5(f))
say(""); say("ALL GATES PASSED -- the raw counts are P1's and July's, the deduplicated non-frame counts P1's rerun, the rosters the adopted ones")
finish(0)
