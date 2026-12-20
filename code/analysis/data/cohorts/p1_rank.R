#!/usr/bin/env Rscript
# p1_rank.R -- corrected-data paper update, P1. The cohort rankings on REPAIRED inputs (the assignment: "Repair the ranking inputs before selecting
# stablecoin-based cohorts"). Adapted from t02_rank.R; every edit is logged in P1_DIFFS.md:
#   (1) the per-address stablecoin metrics are computed twice from the corrected stage (p1_stage.R): uncorrected (each deduplicated row once,
#       legacy rows left out: T02's metric exactly) and corrected (each row counted g times, legacy rows in). The uncorrected rosters must equal
#       T02's certified roster_raw_*.csv address for address and in order (gate G3e), which proves the code; the corrected rosters are new;
#   (2) definitions, window, $1 eligibility, the $1e12 leg cap, sentinels and ties (metric, then address ascending) are T02's, unchanged;
#   (3) the Ether metric (tx_total_nodc_floor, native-Ether incidences) is unchanged: the assignment does not change native-Ether ranking;
#   (4) added: overlaps of each corrected roster with T02's roster and with the baseline, and the baseline's coverage of network stablecoin
#       transfers (Section 3's 37.7% of dollars and 39.7% of records, excluding mints and burns), uncorrected (gate: prints as 37.7 / 39.7) and corrected.
#   STAGE_DIR SCRATCH_DIR OUT_DIR ETHER_FILE BASELINE_RDS BAND_RDS CHUNKS_GLOB T02_RANK_DIR PLAN_JSON REFS_JSON [SLICES=16] [DUCK_*]
source("t02_lib.R")
ST <- sub("/+$", "", env_req("STAGE_DIR")); SCR <- sub("/+$", "", env_req("SCRATCH_DIR")); OUT <- env_req("OUT_DIR")
ETHER <- env_req("ETHER_FILE"); BASE <- env_req("BASELINE_RDS"); BAND <- env_req("BAND_RDS"); CHUNKS <- env_req("CHUNKS_GLOB"); T2R <- env_req("T02_RANK_DIR")
K <- as.integer(Sys.getenv("SLICES", "16")); N <- as.integer(P$roster_n)
dir.create(OUT, recursive = TRUE, showWarnings = FALSE); dir.create(SCR, recursive = TRUE, showWarnings = FALSE)
SLD <- file.path(SCR, "wallet_activity_sc"); dir.create(SLD, showWarnings = FALSE)
R0 <- new_report(file.path(OUT, "p1_rank_report.txt"), "p1_rank.R: stablecoin metrics uncorrected and corrected, rosters, ranking gates")
say(R0, "plan   : md5 %s | script p1_rank.R md5 %s", md5(Sys.getenv("PLAN_JSON", "analysis_plan.json")), md5("p1_rank.R"))
gate(R0, "the Ether metric file is the plan's", identical(unname(md5(ETHER)), P$ether_metric_file_md5), md5(ETHER))
gate(R0, "the baseline roster file is the plan's", identical(unname(md5(BASE)), P$baseline_roster_md5), md5(BASE))
gate(R0, "the corrected stage is complete and its report passed", file.exists(file.path(ST, "_STAGE_DONE")))
con <- duck_open(); on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)
ECOL <- P$ether_metric_column
files <- sort(Sys.glob(file.path(ST, "ym=*", "part.parquet"))); ymv <- as.integer(sub("^.*ym=([0-9]{6}).*$", "\\1", files))
ylo <- as.integer(format(as.Date(P$win_lo), "%Y%m")); yhi <- as.integer(format(as.Date(P$win_hi) - 1, "%Y%m"))
win <- files[ymv >= ylo & ymv <= yhi]; wym <- ymv[ymv >= ylo & ymv <= yhi]
say(R0, "stage  : %s | %d month files in the window", ST, length(win))
# ---- per month, partials by hash slice: uncorrected (non-legacy rows once) and corrected (g copies, legacy rows in) --------------------------
PD <- file.path(SCR, "partials"); dir.create(PD, showWarnings = FALSE)
legs_of <- function(f) sprintf("
  SELECT from_w AS wallet, amount, g, legacy, to_w = '%1$s' AS zero_end FROM read_parquet('%2$s') WHERE %3$s AND amount <= %4$.0f
  UNION ALL
  SELECT to_w AS wallet, amount, g, legacy, from_w = '%1$s' AS zero_end FROM read_parquet('%2$s') WHERE %3$s AND amount <= %4$.0f",
  ZERO, q(f), WINDOW_SQL, CAP)
for (i in seq_along(win)) {
  d <- file.path(PD, sprintf("ym=%d", wym[i]))
  if (dir.exists(d)) { stamp(sprintf("partials ym=%d exist", wym[i])); next }
  tmp <- paste0(d, ".tmp"); unlink(tmp, recursive = TRUE)
  dbExecute(con, sprintf("
    COPY (
      SELECT CAST(hash(wallet) %% %1$d AS INTEGER) AS slice, wallet,
             COUNT(*) FILTER (WHERE NOT legacy) AS n_leg,
             COUNT(*) FILTER (WHERE NOT legacy AND amount >= %2$g) AS n_inc,
             COUNT(*) FILTER (WHERE NOT legacy AND amount >= %2$g AND NOT zero_end) AS n_inc_nomb,
             COALESCE(SUM(amount) FILTER (WHERE NOT legacy AND amount >= %2$g), 0) AS usd_all,
             COALESCE(SUM(amount) FILTER (WHERE NOT legacy AND amount >= %2$g AND NOT zero_end), 0) AS usd_nomb,
             COALESCE(SUM(g) FILTER (WHERE amount >= %2$g), 0) AS n_inc_c,
             COALESCE(SUM(g) FILTER (WHERE amount >= %2$g AND NOT zero_end), 0) AS n_inc_nomb_c,
             COALESCE(SUM(g * amount) FILTER (WHERE amount >= %2$g), 0) AS usd_all_c,
             COALESCE(SUM(g * amount) FILTER (WHERE amount >= %2$g AND NOT zero_end), 0) AS usd_nomb_c
      FROM (%3$s) GROUP BY wallet
    ) TO '%4$s' (FORMAT PARQUET, PARTITION_BY (slice), COMPRESSION ZSTD)", K, FLOOR, legs_of(win[i]), q(tmp)))
  file.rename(tmp, d); stamp(sprintf("partials ym=%d written", wym[i]))
}
for (k in seq_len(K) - 1L) {
  dst <- file.path(SLD, sprintf("slice_%02d.parquet", k)); if (file.exists(dst)) next
  fs <- Sys.glob(file.path(PD, "ym=*", sprintf("slice=%d", k), "*.parquet")); if (!length(fs)) next
  dbExecute(con, sprintf("
    COPY (SELECT wallet, CAST(SUM(n_leg) AS BIGINT) AS n_leg, CAST(SUM(n_inc) AS BIGINT) AS n_inc, CAST(SUM(n_inc_nomb) AS BIGINT) AS n_inc_nomb,
                 SUM(usd_all) AS usd_all, SUM(usd_nomb) AS usd_nomb, CAST(SUM(n_inc_c) AS BIGINT) AS n_inc_c, CAST(SUM(n_inc_nomb_c) AS BIGINT) AS n_inc_nomb_c,
                 SUM(usd_all_c) AS usd_all_c, SUM(usd_nomb_c) AS usd_nomb_c
          FROM read_parquet('%s', hive_partitioning = false) GROUP BY wallet) TO '%s' (FORMAT PARQUET, COMPRESSION ZSTD)",
    q(file.path(PD, "ym=*", sprintf("slice=%d", k), "*.parquet")), q(paste0(dst, ".tmp"))))
  file.rename(paste0(dst, ".tmp"), dst); stamp(sprintf("slice %d written", k))
}
SL <- q(file.path(SLD, "slice_*.parquet")); SR <- stage_rel(ST)
tt <- dbGetQuery(con, sprintf("SELECT CAST(SUM(n_inc) AS DOUBLE) AS inc, CAST(SUM(n_leg) AS DOUBLE) AS legs, CAST(SUM(n_inc_c) AS DOUBLE) AS inc_c,
  COUNT(*) FILTER (WHERE n_inc > 0) AS addr_pos, COUNT(*) FILTER (WHERE n_inc_c > 0) AS addr_pos_c FROM read_parquet('%s')", SL))
dc <- dbGetQuery(con, sprintf("SELECT COUNT(*) FILTER (WHERE NOT legacy AND amount >= %1$g AND amount <= %2$.0f) AS elig, COUNT(*) FILTER (WHERE NOT legacy AND amount <= %2$.0f) AS allrows,
  CAST(SUM(g) FILTER (WHERE amount >= %1$g AND amount <= %2$.0f) AS DOUBLE) AS elig_c FROM %3$s WHERE %4$s", FLOOR, CAP, SR, WINDOW_SQL))
gate(R0, "G3c uncorrected incidences over addresses are twice the eligible non-legacy rows", tt$inc == 2 * dc$elig, sprintf("%s vs 2 x %s", f0(tt$inc), f0(dc$elig)))
gate(R0, "G3c uncorrected legs over addresses are twice the non-legacy rows under the cap", tt$legs == 2 * dc$allrows, sprintf("%s vs 2 x %s", f0(tt$legs), f0(dc$allrows)))
gate(R0, "G3c corrected incidences over addresses are twice the eligible transfers (sum of g, legacy rows in)", tt$inc_c == 2 * dc$elig_c, sprintf("%s vs 2 x %s", f0(tt$inc_c), f0(dc$elig_c)))
say(R0, "population: %s addresses with an eligible incidence uncorrected, %s corrected; incidences %s -> %s (%+.4f%%)", f0(tt$addr_pos), f0(tt$addr_pos_c), f0(tt$inc), f0(tt$inc_c), 100 * (tt$inc_c / tt$inc - 1))
# ---- G3b: uncorrected incidences against the certified chunks (T02's gate, unchanged) -----------------------------------------------------------
OC <- dbGetQuery(con, sprintf("SELECT wallet, COUNT(*) AS legs FROM (SELECT from_w AS wallet FROM %1$s WHERE %2$s AND amount > %3$.0f AND NOT legacy
  UNION ALL SELECT to_w AS wallet FROM %1$s WHERE %2$s AND amount > %3$.0f AND NOT legacy) GROUP BY 1", SR, WINDOW_SQL, CAP))
dbExecute(con, sprintf("CREATE OR REPLACE TEMP TABLE ch AS SELECT lower(id) AS wallet, CAST(SUM(stable_count) AS DOUBLE) AS n FROM read_parquet('%s') GROUP BY 1", q(CHUNKS)))
duckdb_register(con, "oc_df", if (nrow(OC)) OC else data.frame(wallet = character(0), legs = numeric(0)), overwrite = TRUE)
g3b <- dbGetQuery(con, sprintf("WITH o AS (SELECT wallet, SUM(legs) AS over_n FROM oc_df GROUP BY 1)
  SELECT COUNT(*) AS wallets, COUNT(*) FILTER (WHERE c.n <> COALESCE(s.n_inc, 0) + COALESCE(o.over_n, 0)) AS differ
  FROM ch c LEFT JOIN read_parquet('%s') s ON c.wallet = s.wallet LEFT JOIN o ON c.wallet = o.wallet", SL))
gate(R0, "G3b uncorrected incidences per address equal SUM(stable_count) of the certified chunks", g3b$differ == 0 && g3b$wallets > 0, sprintf("%s addresses, %s differ", f0(g3b$wallets), f0(g3b$differ)))
# ---- the Ether ranking: G3a (unchanged) --------------------------------------------------------------------------------------------------------
br <- readRDS(BASE); bd <- readRDS(BAND)
bw <- tolower(as.character(br$wallet)); ow <- tolower(as.character(bd$wallet)); nb <- length(ow)
ET <- dbGetQuery(con, sprintf("SELECT wallet AS address, CAST(%1$s AS DOUBLE) AS metric FROM read_parquet('%2$s')
  WHERE wallet IS NOT NULL AND wallet NOT IN (%3$s) ORDER BY %1$s DESC, wallet LIMIT %4$d", ECOL, q(ETHER), SENT_SQL, N + nb))
gate(R0, "G3a the ranking source reproduces the baseline roster, in order", identical(ET$address[seq_len(N)], bw), sprintf("%d addresses", length(bw)))
gate(R0, "G3a the ranking source reproduces the lower-band roster (ranks 1,001-10,000), in order", identical(ET$address[N + seq_len(nb)], ow), sprintf("%d addresses", nb))
write_csv_doc(data.frame(address = ET$address, rank_eth_order = seq_len(nrow(ET)), metric = ET$metric, stringsAsFactors = FALSE), file.path(OUT, "ether_rank_1_10000.csv"),
  c("Ranks 1-10,000 by native-Ether incidences of at least $1 (tx_total_nodc_floor), ties by address ascending: the baseline (1-1,000) and the lower band (1,001-10,000). Unchanged by the correction."))
he <- dbGetQuery(con, sprintf("SELECT CAST(%1$s AS DOUBLE) AS v, CAST(COUNT(*) AS DOUBLE) AS n FROM read_parquet('%2$s')
  WHERE wallet IS NOT NULL AND wallet NOT IN (%3$s) AND %1$s > 0 GROUP BY 1 ORDER BY 1 DESC", ECOL, q(ETHER), SENT_SQL))
he$rank <- 1 + c(0, cumsum(he$n)[-nrow(he)]); nE <- sum(he$n); duckdb_register(con, "hist_e", he, overwrite = TRUE)
TE <- dbGetQuery(con, sprintf("SELECT CAST(SUM(%s) AS DOUBLE) AS t FROM read_parquet('%s') WHERE wallet IS NOT NULL AND wallet NOT IN (%s)", ECOL, q(ETHER), SENT_SQL))$t
# ---- the stablecoin rankings and the mixed score, once per version ------------------------------------------------------------------------------
rank_version <- function(ver) {
  ninc <- if (ver == "corrected") "n_inc_c" else "n_inc"; usdn <- if (ver == "corrected") "usd_nomb_c" else "usd_nomb"
  hs <- dbGetQuery(con, sprintf("SELECT CAST(%1$s AS DOUBLE) AS v, CAST(COUNT(*) AS DOUBLE) AS n FROM read_parquet('%2$s') WHERE wallet NOT IN (%3$s) AND %1$s > 0 GROUP BY 1 ORDER BY 1 DESC", ninc, SL, SENT_SQL))
  hs$rank <- 1 + c(0, cumsum(hs$n)[-nrow(hs)]); nS <- sum(hs$n); duckdb_register(con, "hist_s", hs, overwrite = TRUE)
  FRAME <- 0; nBoth <- 0; cand <- list()
  for (k in seq_len(K) - 1L) {
    fk <- file.path(SLD, sprintf("slice_%02d.parquet", k))
    s_cte <- if (file.exists(fk)) sprintf("SELECT wallet, CAST(%s AS DOUBLE) AS S FROM read_parquet('%s') WHERE wallet NOT IN (%s) AND %s > 0", ninc, q(fk), SENT_SQL, ninc) else
      "SELECT CAST(NULL AS VARCHAR) AS wallet, CAST(NULL AS DOUBLE) AS S WHERE FALSE"
    dbExecute(con, sprintf("
      CREATE OR REPLACE TEMP TABLE j AS
      WITH e AS (SELECT wallet, CAST(%1$s AS DOUBLE) AS E FROM read_parquet('%2$s') WHERE wallet IS NOT NULL AND wallet NOT IN (%3$s) AND %1$s > 0 AND hash(wallet) %% %4$d = %5$d),
           s AS (%6$s)
      SELECT COALESCE(e.wallet, s.wallet) AS wallet, COALESCE(e.E, 0) AS E, COALESCE(s.S, 0) AS S, COALESCE(he.rank, %7$.0f) AS rank_e, COALESCE(hs.rank, %8$.0f) AS rank_s,
             COALESCE(he.rank, %7$.0f) + COALESCE(hs.rank, %8$.0f) AS score
      FROM e FULL OUTER JOIN s ON e.wallet = s.wallet LEFT JOIN hist_e he ON he.v = e.E LEFT JOIN hist_s hs ON hs.v = s.S", ECOL, q(ETHER), SENT_SQL, K, k, s_cte, nE + 1, nS + 1))
    cnt <- dbGetQuery(con, "SELECT CAST(COUNT(*) AS DOUBLE) AS n, CAST(COUNT(*) FILTER (WHERE E > 0 AND S > 0) AS DOUBLE) AS b FROM j")
    FRAME <- FRAME + cnt$n; nBoth <- nBoth + cnt$b
    cand[[length(cand) + 1L]] <- dbGetQuery(con, sprintf("SELECT * FROM j ORDER BY score, wallet LIMIT %d", N + 50L))
  }
  C <- do.call(rbind, cand); C <- C[order(C$score, C$wallet, method = "radix"), ]
  gate(R0, sprintf("%s: the frame is the union of the two series' positive addresses", ver), FRAME == nE + nS - nBoth, sprintf("%s = %s + %s - %s", f0(FRAME), f0(nE), f0(nS), f0(nBoth)))
  mix <- C[seq_len(N), ]
  top_by <- function(m) dbGetQuery(con, sprintf("SELECT wallet AS address, CAST(%1$s AS DOUBLE) AS metric FROM read_parquet('%2$s') WHERE wallet NOT IN (%3$s) AND %1$s > 0 ORDER BY %1$s DESC, wallet LIMIT %4$d", m, SL, SENT_SQL, N + 1L))
  tc <- top_by(ninc); tu <- top_by(usdn)
  say(R0, "%s: sc_count cutoff %s at rank %d, %s next | sc_usd cutoff $%s, $%s next | mixed cutoff score %s, next %s; tied at the cutoff %d", ver,
      f0(tc$metric[N]), N, f0(tc$metric[N + 1L]), f0(tu$metric[N]), f0(tu$metric[N + 1L]), f0(mix$score[N]), f0(C$score[N + 1L]), sum(C$score == mix$score[N]))
  list(sc_count = data.frame(rank = seq_len(N), address = tc$address[seq_len(N)], score = tc$metric[seq_len(N)], stringsAsFactors = FALSE),
       mixed_ranksum = data.frame(rank = seq_len(N), address = mix$wallet, score = mix$score, stringsAsFactors = FALSE),
       sc_usd = data.frame(rank = seq_len(N), address = tu$address[seq_len(N)], score = tu$metric[seq_len(N)], stringsAsFactors = FALSE),
       frame = c(frame = FRAME, n_eth = nE, n_sc = nS, n_both = nBoth, cut_score = mix$score[N], next_score = C$score[N + 1L], n_at_cut = sum(C$score == mix$score[N])), hs = hs, nS = nS)
}
U <- rank_version("uncorrected")
for (co in c("sc_count", "mixed_ranksum", "sc_usd")) {
  t2 <- read_roster(file.path(T2R, sprintf("roster_raw_%s.csv", co)))
  gate(R0, sprintf("G3e uncorrected %s reproduces T02's certified roster, address for address and in order, with its scores", co),
       identical(U[[co]]$address, t2$address) && isTRUE(all.equal(U[[co]]$score, as.numeric(t2$score), tolerance = 1e-12)), sprintf("%d addresses", nrow(t2)))
}
Cv <- rank_version("corrected")
ROST <- list(baseline = data.frame(rank = seq_len(N), address = ET$address[seq_len(N)], score = ET$metric[seq_len(N)], stringsAsFactors = FALSE),
             sc_count = Cv$sc_count, mixed_ranksum = Cv$mixed_ranksum, sc_usd = Cv$sc_usd)
# ---- members' metrics, roster files, overlaps --------------------------------------------------------------------------------------------------
UN <- unique(unlist(lapply(ROST, function(x) x$address))); register_roster(con, "un", UN)
MS <- dbGetQuery(con, sprintf("SELECT wallet AS address, CAST(n_inc_c AS DOUBLE) AS n_inc_sc, CAST(n_inc AS DOUBLE) AS n_inc_sc_uncorrected, usd_nomb_c AS usd_sc_nomb, usd_nomb AS usd_sc_nomb_uncorrected
  FROM read_parquet('%s') WHERE wallet IN (SELECT wallet FROM un)", SL))
ME <- dbGetQuery(con, sprintf("SELECT wallet AS address, CAST(%s AS DOUBLE) AS n_inc_eth FROM read_parquet('%s') WHERE wallet IN (SELECT wallet FROM un)", ECOL, q(ETHER)))
rank_of <- function(v, h, nz) { r <- h$rank[match(v, h$v)]; ifelse(v > 0, r, 1 + nz) }
addr_md5 <- function(a) { f <- tempfile(); writeLines(sort(a), f); m <- md5(f); unlink(f); m }   # md5 of the sorted address list, one per line, LF-terminated
OV <- list(); SH <- list()
for (co in names(ROST)) {
  x <- ROST[[co]]; ms <- MS[match(x$address, MS$address), ]; me <- ME[match(x$address, ME$address), ]
  x$n_inc_sc <- ifelse(is.na(ms$n_inc_sc), 0, ms$n_inc_sc); x$usd_sc_nomb <- ifelse(is.na(ms$usd_sc_nomb), 0, ms$usd_sc_nomb)
  x$n_inc_sc_uncorrected <- ifelse(is.na(ms$n_inc_sc_uncorrected), 0, ms$n_inc_sc_uncorrected); x$usd_sc_nomb_uncorrected <- ifelse(is.na(ms$usd_sc_nomb_uncorrected), 0, ms$usd_sc_nomb_uncorrected)
  x$n_inc_eth <- ifelse(is.na(me$n_inc_eth), 0, me$n_inc_eth); x$rank_eth <- rank_of(x$n_inc_eth, he, nE); x$rank_sc <- rank_of(x$n_inc_sc, Cv$hs, Cv$nS)
  gate(R0, sprintf("G3d %s has %d distinct valid addresses and no sentinel", co, N), nrow(x) == N && !anyDuplicated(x$address) && all(grepl(ADDR_RE, x$address)) && !any(x$address %in% P$sentinels))
  if (co == "mixed_ranksum") gate(R0, "the corrected mixed roster's score is rank_eth + rank_sc (corrected) for every member", all(x$score == x$rank_eth + x$rank_sc))
  write_csv_doc(x, file.path(OUT, sprintf("roster_raw_%s.csv", co)), c(
    sprintf("Roster %s on the CORRECTED stage, before categories. score: %s.", co, switch(co, baseline = "native-Ether incidences of at least $1 (the baseline metric, unchanged)",
      sc_count = "stablecoin transfer incidences of at least $1, each deduplicated row counted g times (T4's genuine copies) and legacy-contract legs included",
      mixed_ranksum = "rank_eth + rank_sc (lower first), rank_sc on the corrected incidences", sc_usd = "dollars at par of eligible legs, both sides, excluding zero-address legs, g copies, legacy legs included")),
    "Window 2020-01-01 to 2025-01-01. Ranks over all addresses less the two sentinels; ties by address ascending. *_uncorrected columns: the same metric with each row once and no legacy legs (T02's)."))
  t2 <- if (co == "baseline") ROST$baseline else read_roster(file.path(T2R, sprintf("roster_raw_%s.csv", co)))
  OV[[co]] <- data.frame(cohort = co, members = N, also_in_certified_cohort = sum(x$address %in% t2$address), entered = sum(!x$address %in% t2$address), left = sum(!t2$address %in% x$address),
                         also_on_baseline = sum(x$address %in% bw), certified_also_on_baseline = sum(t2$address %in% bw), roster_md5 = md5(file.path(OUT, sprintf("roster_raw_%s.csv", co))),
                         roster_address_list_md5 = addr_md5(x$address), stringsAsFactors = FALSE)
  TSc <- dbGetQuery(con, sprintf("SELECT CAST(SUM(n_inc_c) AS DOUBLE) AS t, SUM(usd_nomb_c) AS u FROM read_parquet('%s') WHERE wallet NOT IN (%s)", SL, SENT_SQL))
  SH[[co]] <- data.frame(cohort = co, share_eth_incidences = sum(x$n_inc_eth) / TE, share_sc_incidences_corrected = sum(x$n_inc_sc) / TSc$t, share_sc_dollars_nomb_corrected = sum(x$usd_sc_nomb) / TSc$u,
                         median_rank_eth = stats::median(x$rank_eth), n_rank_eth_le_1000 = sum(x$rank_eth <= 1000), n_no_eth = sum(x$n_inc_eth == 0), n_no_sc = sum(x$n_inc_sc == 0), stringsAsFactors = FALSE)
}
OVD <- do.call(rbind, OV); write_csv_doc(OVD, file.path(OUT, "roster_overlap_corrected_vs_certified.csv"), c(
  "Each corrected roster against T02's certified roster of the same rule and against the baseline. entered/left: members gained/lost by repairing the ranking inputs.",
  "roster_md5: md5 of roster_raw_<cohort>.csv; roster_address_list_md5: md5 of the sorted address list, one address per line, each line LF-terminated. Units: addresses."))
write_csv_doc(do.call(rbind, SH), file.path(OUT, "roster_population_shares.csv"), "Each corrected roster's share of eligible Ether incidences and of corrected stablecoin incidences and dollars (excluding zero-address legs), both less the two sentinels.")
for (i in seq_len(nrow(OVD))) with(OVD[i, ], say(R0, "%-14s kept %4d of the certified roster, entered %4d, left %4d | on the baseline %4d (certified %4d)", cohort, also_in_certified_cohort, entered, left, also_on_baseline, certified_also_on_baseline))
write_csv_doc(data.frame(version = c("uncorrected", "corrected"), rbind(U$frame, Cv$frame)), file.path(OUT, "mixed_frame.csv"), "The mixed cohort's frame, uncorrected (T02's) and corrected: addresses in either series, cutoff scores, ties at the cutoff.")
# ---- the baseline's coverage of network stablecoin transfers (Section 3): each transfer once, in window, at least $1, sender != receiver, no zero-address end
register_roster(con, "base", bw)
cv <- dbGetQuery(con, sprintf("
  SELECT CAST(COUNT(*) FILTER (WHERE NOT legacy) AS DOUBLE) AS rec_u, SUM(amount) FILTER (WHERE NOT legacy) AS usd_u,
         CAST(COUNT(*) FILTER (WHERE NOT legacy AND (from_w IN (SELECT wallet FROM base) OR to_w IN (SELECT wallet FROM base))) AS DOUBLE) AS rec_u_b,
         SUM(amount) FILTER (WHERE NOT legacy AND (from_w IN (SELECT wallet FROM base) OR to_w IN (SELECT wallet FROM base))) AS usd_u_b,
         CAST(SUM(g) AS DOUBLE) AS rec_c, SUM(g * amount) AS usd_c,
         CAST(SUM(g) FILTER (WHERE from_w IN (SELECT wallet FROM base) OR to_w IN (SELECT wallet FROM base)) AS DOUBLE) AS rec_c_b,
         SUM(g * amount) FILTER (WHERE from_w IN (SELECT wallet FROM base) OR to_w IN (SELECT wallet FROM base)) AS usd_c_b
  FROM %s WHERE %s AND amount >= %g AND from_w <> to_w AND from_w <> '%s' AND to_w <> '%s'", SR, WINDOW_SQL, FLOOR, ZERO, ZERO))
gate(R0, "the uncorrected baseline coverage prints as Section 3's 37.7% of dollars and 39.7% of records", prints_as(100 * cv$usd_u_b / cv$usd_u, 37.7, 0.1) && prints_as(100 * cv$rec_u_b / cv$rec_u, 39.7, 0.1),
     sprintf("%.4f%% of $%.6e, %.4f%% of %s records", 100 * cv$usd_u_b / cv$usd_u, cv$usd_u, 100 * cv$rec_u_b / cv$rec_u, f0(cv$rec_u)), hard = FALSE)
CVD <- data.frame(version = c("uncorrected", "corrected"), network_records = c(cv$rec_u, cv$rec_c), network_usd = c(cv$usd_u, cv$usd_c), baseline_records = c(cv$rec_u_b, cv$rec_c_b),
                  baseline_usd = c(cv$usd_u_b, cv$usd_c_b), share_records_pct = 100 * c(cv$rec_u_b / cv$rec_u, cv$rec_c_b / cv$rec_c), share_usd_pct = 100 * c(cv$usd_u_b / cv$usd_u, cv$usd_c_b / cv$usd_c))
write_csv_doc(CVD, file.path(OUT, "baseline_network_coverage.csv"), c(
  "Section 3: transfers touching the baseline's 1,000 addresses as a share of all stablecoin transfers, each transfer counted once, in [2020-01-01, 2025-01-01), at least $1 at par, sender != receiver, excluding mints and burns (zero address at either end).",
  "uncorrected: each deduplicated row once, legacy-contract legs out (the printed basis). corrected: each row counted g times (T4's genuine copies), legacy-contract legs in. Units: transfers (records), dollars at par."))
say(R0, "baseline coverage: uncorrected %.3f%% of dollars, %.3f%% of records | corrected %.3f%% of dollars, %.3f%% of records", CVD$share_usd_pct[1], CVD$share_records_pct[1], CVD$share_usd_pct[2], CVD$share_records_pct[2])
flush_report(R0)
cat("ALL GATES PASSED\n")
