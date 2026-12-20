#!/usr/bin/env Rscript
# t02_rank.R -- the per-address stablecoin metrics over the whole population, the three new rosters and the checks on them.
#   STAGE_DIR SCRATCH_DIR OUT_DIR ETHER_FILE BASELINE_RDS BAND_RDS CHUNKS_GLOB PLAN_JSON REFS_JSON [SLICES=16] [DUCK_*]
# No outcome is read here. Writes OUT_DIR/wallet_activity_sc/slice_*.parquet, roster_raw_<cohort>.csv, rank_report.txt.
# Gates G3a-G3d of the plan. The aggregation is per month, then per hash slice of the address, so no single group-by holds
# the whole population; the mixed score is computed slice by slice from rank tables built by counting (a window over
# 182M rows was OOM-killed in P1's rerun, job 12725263).
source("t02_lib.R")
ST <- sub("/+$", "", env_req("STAGE_DIR")); SCR <- sub("/+$", "", env_req("SCRATCH_DIR")); OUT <- env_req("OUT_DIR")
ETHER <- env_req("ETHER_FILE"); BASE <- env_req("BASELINE_RDS"); BAND <- env_req("BAND_RDS"); CHUNKS <- env_req("CHUNKS_GLOB")
K <- as.integer(Sys.getenv("SLICES", "16")); N <- as.integer(P$roster_n)
dir.create(OUT, recursive = TRUE, showWarnings = FALSE); dir.create(SCR, recursive = TRUE, showWarnings = FALSE)
SLD <- file.path(OUT, "wallet_activity_sc"); dir.create(SLD, showWarnings = FALSE)
R0 <- new_report(file.path(OUT, "rank_report.txt"), "t02_rank.R: stablecoin metrics, rosters, ranking gates")
say(R0, "plan   : md5 %s | script t02_rank.R md5 %s", md5(Sys.getenv("PLAN_JSON", "analysis_plan.json")), md5("t02_rank.R"))
say(R0, "ether  : %s md5 %s", ETHER, md5(ETHER))
gate(R0, "the Ether metric file is the plan's", identical(unname(md5(ETHER)), P$ether_metric_file_md5), md5(ETHER))
gate(R0, "the baseline roster file is the plan's", identical(unname(md5(BASE)), P$baseline_roster_md5), md5(BASE))
con <- duck_open(); on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)
ECOL <- P$ether_metric_column
files <- sort(Sys.glob(file.path(ST, "ym=*", "part.parquet")))
ymv <- as.integer(sub("^.*ym=([0-9]{6}).*$", "\\1", files))
ylo <- as.integer(format(as.Date(P$win_lo), "%Y%m")); yhi <- as.integer(format(as.Date(P$win_hi) - 1, "%Y%m"))
win <- files[ymv >= ylo & ymv <= yhi]; wym <- ymv[ymv >= ylo & ymv <= yhi]
say(R0, "stage  : %s | %d month files in the window", ST, length(win))
# ---- per month, partials by hash slice ----------------------------------------------------------------------------
PD <- file.path(SCR, "partials"); dir.create(PD, showWarnings = FALSE)
legs_of <- function(f) sprintf("
  SELECT from_w AS wallet, amount, to_w = '%1$s' AS zero_end FROM read_parquet('%2$s') WHERE %3$s AND amount <= %4$.0f
  UNION ALL
  SELECT to_w AS wallet, amount, from_w = '%1$s' AS zero_end FROM read_parquet('%2$s') WHERE %3$s AND amount <= %4$.0f",
  ZERO, q(f), WINDOW_SQL, CAP)
for (i in seq_along(win)) {
  d <- file.path(PD, sprintf("ym=%d", wym[i]))
  if (dir.exists(d)) { stamp(sprintf("partials ym=%d exist", wym[i])); next }
  tmp <- paste0(d, ".tmp"); unlink(tmp, recursive = TRUE)
  dbExecute(con, sprintf("
    COPY (
      SELECT CAST(hash(wallet) %% %d AS INTEGER) AS slice, wallet,
             COUNT(*) AS n_leg,
             COUNT(*) FILTER (WHERE amount >= %g) AS n_inc,
             COUNT(*) FILTER (WHERE amount >= %g AND NOT zero_end) AS n_inc_nomb,
             COALESCE(SUM(amount) FILTER (WHERE amount >= %g), 0) AS usd_all,
             COALESCE(SUM(amount) FILTER (WHERE amount >= %g AND NOT zero_end), 0) AS usd_nomb
      FROM (%s) GROUP BY wallet
    ) TO '%s' (FORMAT PARQUET, PARTITION_BY (slice), COMPRESSION ZSTD)", K, FLOOR, FLOOR, FLOOR, FLOOR, legs_of(win[i]), q(tmp)))
  file.rename(tmp, d); stamp(sprintf("partials ym=%d written", wym[i]))
}
# ---- per slice, the addresses ---------------------------------------------------------------------------------------
for (k in seq_len(K) - 1L) {
  dst <- file.path(SLD, sprintf("slice_%02d.parquet", k))
  if (file.exists(dst)) next
  fs <- Sys.glob(file.path(PD, "ym=*", sprintf("slice=%d", k), "*.parquet"))
  if (!length(fs)) { stamp(sprintf("slice %d: no addresses", k)); next }
  dbExecute(con, sprintf("
    COPY (SELECT wallet, CAST(SUM(n_leg) AS BIGINT) AS n_leg, CAST(SUM(n_inc) AS BIGINT) AS n_inc, CAST(SUM(n_inc_nomb) AS BIGINT) AS n_inc_nomb,
                 SUM(usd_all) AS usd_all, SUM(usd_nomb) AS usd_nomb
          FROM read_parquet('%s', hive_partitioning = false) GROUP BY wallet)
    TO '%s' (FORMAT PARQUET, COMPRESSION ZSTD)", q(file.path(PD, "ym=*", sprintf("slice=%d", k), "*.parquet")), q(paste0(dst, ".tmp"))))
  file.rename(paste0(dst, ".tmp"), dst); stamp(sprintf("slice %d written", k))
}
SL <- q(file.path(SLD, "slice_*.parquet"))
tt <- dbGetQuery(con, sprintf("SELECT COUNT(*) AS addr, COUNT(*) FILTER (WHERE n_inc > 0) AS addr_pos, CAST(SUM(n_inc) AS DOUBLE) AS inc,
  CAST(SUM(n_leg) AS DOUBLE) AS legs FROM read_parquet('%s')", SL))
say(R0, "population: %s addresses with a stablecoin leg in the window, %s with an eligible incidence; %s incidences", f0(tt$addr), f0(tt$addr_pos), f0(tt$inc))
# ---- G3c: against the stage, counted directly -----------------------------------------------------------------------
SR <- stage_rel(ST)
dc <- dbGetQuery(con, sprintf("SELECT COUNT(*) FILTER (WHERE amount >= %g AND amount <= %.0f) AS elig, COUNT(*) FILTER (WHERE amount <= %.0f) AS allrows,
  COUNT(*) FILTER (WHERE amount > %.0f) AS over_cap FROM %s WHERE %s", FLOOR, CAP, CAP, CAP, SR, WINDOW_SQL))
gate(R0, "G3c the sum of incidences over addresses is twice the eligible rows of the stage", tt$inc == 2 * dc$elig, sprintf("%s vs 2 x %s", f0(tt$inc), f0(dc$elig)))
gate(R0, "G3c the sum of legs over addresses is twice the rows of the stage under the cap", tt$legs == 2 * dc$allrows, sprintf("%s vs 2 x %s", f0(tt$legs), f0(dc$allrows)))
OC <- dbGetQuery(con, sprintf("
  SELECT wallet, symbol, zero_end, COUNT(*) AS legs, SUM(amount) AS usd FROM (
    SELECT from_w AS wallet, symbol, amount, to_w = '%1$s' AS zero_end FROM %2$s WHERE %3$s AND amount > %4$.0f
    UNION ALL SELECT to_w AS wallet, symbol, amount, from_w = '%1$s' AS zero_end FROM %2$s WHERE %3$s AND amount > %4$.0f
  ) GROUP BY ALL ORDER BY legs DESC", ZERO, SR, WINDOW_SQL, CAP))
write_csv_doc(OC, file.path(OUT, "over_cap_legs_by_wallet.csv"), c(
  "In-window stablecoin legs with par value above the plan's $1e12 cap, per address side, removed from every T2 metric, stream and FIFO event.",
  "Denominator: none. Units: legs = address sides, dollars at par (not dollar amounts in any economic sense)."))
say(R0, "over-cap rows in the window: %s (%s address sides, %d addresses)", f0(dc$over_cap), f0(sum(OC$legs)), length(unique(OC$wallet)))
# ---- G3b: stablecoin incidences against the certified chunks ---------------------------------------------------------
dbExecute(con, sprintf("CREATE OR REPLACE TEMP TABLE ch AS SELECT lower(id) AS wallet, CAST(SUM(stable_count) AS DOUBLE) AS n FROM read_parquet('%s') GROUP BY 1", q(CHUNKS)))
duckdb_register(con, "oc_df", if (nrow(OC)) OC[, c("wallet", "legs")] else data.frame(wallet = character(0), legs = numeric(0)), overwrite = TRUE)
g3b <- dbGetQuery(con, sprintf("
  WITH o AS (SELECT wallet, SUM(legs) AS over_n FROM oc_df GROUP BY 1)
  SELECT COUNT(*) AS wallets, COUNT(*) FILTER (WHERE c.n > 0) AS wallets_pos,
         COUNT(*) FILTER (WHERE c.n <> COALESCE(s.n_inc, 0) + COALESCE(o.over_n, 0)) AS differ,
         SUM(c.n) AS n_chunks, SUM(COALESCE(s.n_inc, 0)) AS n_mine, SUM(COALESCE(o.over_n, 0)) AS over_n
  FROM ch c LEFT JOIN read_parquet('%s') s ON c.wallet = s.wallet LEFT JOIN o ON c.wallet = o.wallet", SL))
gate(R0, "G3b incidences per address equal SUM(stable_count) of the certified chunks", g3b$differ == 0 && g3b$wallets > 0,
     sprintf("%s addresses compared (%s with incidences), %s differ; %s vs %s incidences; over-cap sides added back: %s",
             f0(g3b$wallets), f0(g3b$wallets_pos), f0(g3b$differ), f0(g3b$n_chunks), f0(g3b$n_mine), f0(g3b$over_n)))
# ---- the Ether ranking: G3a ---------------------------------------------------------------------------------------
br <- readRDS(BASE); bd <- readRDS(BAND)
bw <- tolower(as.character(br$wallet)); ow <- tolower(as.character(bd$wallet)); nb <- length(ow)
ET <- dbGetQuery(con, sprintf("SELECT wallet AS address, CAST(%1$s AS DOUBLE) AS metric FROM read_parquet('%2$s')
  WHERE wallet IS NOT NULL AND wallet NOT IN (%3$s) ORDER BY %1$s DESC, wallet LIMIT %4$d", ECOL, q(ETHER), SENT_SQL, N + nb))
gate(R0, "G3a the ranking source reproduces the baseline roster, in order", identical(ET$address[seq_len(N)], bw), sprintf("%d addresses", length(bw)))
gate(R0, "G3a the ranking source reproduces the lower-band roster, in order", identical(ET$address[N + seq_len(nb)], ow), sprintf("%d addresses", nb))
# ---- the rank tables, by counting ---------------------------------------------------------------------------------
he <- dbGetQuery(con, sprintf("SELECT CAST(%1$s AS DOUBLE) AS v, CAST(COUNT(*) AS DOUBLE) AS n FROM read_parquet('%2$s')
  WHERE wallet IS NOT NULL AND wallet NOT IN (%3$s) AND %1$s > 0 GROUP BY 1 ORDER BY 1 DESC", ECOL, q(ETHER), SENT_SQL))
hs <- dbGetQuery(con, sprintf("SELECT CAST(n_inc AS DOUBLE) AS v, CAST(COUNT(*) AS DOUBLE) AS n FROM read_parquet('%s')
  WHERE wallet NOT IN (%s) AND n_inc > 0 GROUP BY 1 ORDER BY 1 DESC", SL, SENT_SQL))
he$rank <- 1 + c(0, cumsum(he$n)[-nrow(he)]); hs$rank <- 1 + c(0, cumsum(hs$n)[-nrow(hs)])
nE <- sum(he$n); nS <- sum(hs$n)
duckdb_register(con, "hist_e", he, overwrite = TRUE); duckdb_register(con, "hist_s", hs, overwrite = TRUE)
TE <- dbGetQuery(con, sprintf("SELECT CAST(SUM(%s) AS DOUBLE) AS t FROM read_parquet('%s') WHERE wallet IS NOT NULL AND wallet NOT IN (%s)", ECOL, q(ETHER), SENT_SQL))$t
TS <- dbGetQuery(con, sprintf("SELECT CAST(SUM(n_inc) AS DOUBLE) AS t, SUM(usd_nomb) AS u FROM read_parquet('%s') WHERE wallet NOT IN (%s)", SL, SENT_SQL))
# ---- the mixed score, slice by slice ------------------------------------------------------------------------------
# The whole frame, one-sided addresses included: a zero on a series takes that series' last rank (1 + its positive count).
FRAME <- 0; nBoth <- 0; cand <- list()
for (k in seq_len(K) - 1L) {
  fk <- file.path(SLD, sprintf("slice_%02d.parquet", k))
  s_cte <- if (file.exists(fk)) sprintf("SELECT wallet, CAST(n_inc AS DOUBLE) AS S FROM read_parquet('%s') WHERE wallet NOT IN (%s) AND n_inc > 0", q(fk), SENT_SQL) else
    "SELECT CAST(NULL AS VARCHAR) AS wallet, CAST(NULL AS DOUBLE) AS S WHERE FALSE"
  dbExecute(con, sprintf("
    CREATE OR REPLACE TEMP TABLE j AS
    WITH e AS (SELECT wallet, CAST(%1$s AS DOUBLE) AS E FROM read_parquet('%2$s')
               WHERE wallet IS NOT NULL AND wallet NOT IN (%3$s) AND %1$s > 0 AND hash(wallet) %% %4$d = %5$d),
         s AS (%6$s)
    SELECT COALESCE(e.wallet, s.wallet) AS wallet, COALESCE(e.E, 0) AS E, COALESCE(s.S, 0) AS S,
           COALESCE(he.rank, %7$.0f) AS rank_e, COALESCE(hs.rank, %8$.0f) AS rank_s,
           COALESCE(he.rank, %7$.0f) + COALESCE(hs.rank, %8$.0f) AS score
    FROM e FULL OUTER JOIN s ON e.wallet = s.wallet LEFT JOIN hist_e he ON he.v = e.E LEFT JOIN hist_s hs ON hs.v = s.S",
    ECOL, q(ETHER), SENT_SQL, K, k, s_cte, nE + 1, nS + 1))
  cnt <- dbGetQuery(con, "SELECT CAST(COUNT(*) AS DOUBLE) AS n, CAST(COUNT(*) FILTER (WHERE E > 0 AND S > 0) AS DOUBLE) AS b FROM j")
  FRAME <- FRAME + cnt$n; nBoth <- nBoth + cnt$b
  cand[[length(cand) + 1L]] <- dbGetQuery(con, sprintf("SELECT * FROM j ORDER BY score, wallet LIMIT %d", N + 50L))
}
C <- do.call(rbind, cand); C <- C[order(C$score, C$wallet, method = "radix"), ]
gate(R0, "the frame is the union of the two series' positive addresses", FRAME == nE + nS - nBoth, sprintf("%s = %s + %s - %s", f0(FRAME), f0(nE), f0(nS), f0(nBoth)))
gate(R0, "the mixed score has at least N candidates", nrow(C) >= N, sprintf("%d", nrow(C)))
mix <- C[seq_len(N), ]; cut_score <- mix$score[N]
n_at_cut <- sum(C$score == cut_score); next_score <- if (nrow(C) > N) C$score[N + 1L] else NA_real_
say(R0, "mixed frame: %s addresses (%s with Ether incidences, %s with stablecoin incidences, %s with both)", f0(FRAME), f0(nE), f0(nS), f0(nBoth))
say(R0, "mixed cutoff: score %s at rank %d, next score %s; %d candidate(s) tied at the cutoff; %d member(s) one-sided", f0(cut_score), N, f0(next_score), n_at_cut, sum(mix$E == 0 | mix$S == 0))
# ---- the stablecoin rankings --------------------------------------------------------------------------------------
top_by <- function(m) dbGetQuery(con, sprintf("SELECT wallet AS address, CAST(%1$s AS DOUBLE) AS metric FROM read_parquet('%2$s')
  WHERE wallet NOT IN (%3$s) AND %1$s > 0 ORDER BY %1$s DESC, wallet LIMIT %4$d", m, SL, SENT_SQL, N + 1L))
tc <- top_by("n_inc"); tu <- top_by("usd_nomb"); tn <- top_by("n_inc_nomb")
gate(R0, "the count ranking has N addresses", nrow(tc) >= N); gate(R0, "the dollar ranking has N addresses", nrow(tu) >= N)
say(R0, "sc_count cutoff: %s incidences at rank %d, %s at rank %d", f0(tc$metric[N]), N, f0(tc$metric[min(N + 1L, nrow(tc))]), N + 1L)
say(R0, "sc_usd cutoff  : $%s at rank %d, $%s at rank %d", f0(tu$metric[N]), N, f0(tu$metric[min(N + 1L, nrow(tu))]), N + 1L)
ROST <- list(baseline = data.frame(rank = seq_len(N), address = ET$address[seq_len(N)], score = ET$metric[seq_len(N)], stringsAsFactors = FALSE),
             sc_count = data.frame(rank = seq_len(N), address = tc$address[seq_len(N)], score = tc$metric[seq_len(N)], stringsAsFactors = FALSE),
             mixed_ranksum = data.frame(rank = seq_len(N), address = mix$wallet, score = mix$score, stringsAsFactors = FALSE),
             sc_usd = data.frame(rank = seq_len(N), address = tu$address[seq_len(N)], score = tu$metric[seq_len(N)], stringsAsFactors = FALSE))
chg <- setdiff(tc$address[seq_len(N)], tn$address[seq_len(N)])
say(R0, "sensitivity of sc_count to leaving mint and burn legs out of the metric: %d of %d members change", length(chg), N)
write_csv_doc(data.frame(metric = "members_changed_if_mint_burn_legs_left_out", value = length(chg)), file.path(OUT, "sc_count_nomb_sensitivity.csv"), c(
  "Membership sensitivity of sc_count: how many of its 1,000 members leave if legs with the zero address at one end are left out of the count metric. Denominator: 1,000 addresses. No outcome is computed for the alternative."))
# ---- the metrics of every member, and each roster's share of the population ------------------------------------------
UN <- unique(unlist(lapply(ROST, function(x) x$address)))
register_roster(con, "un", UN)
MS <- dbGetQuery(con, sprintf("SELECT wallet AS address, CAST(n_inc AS DOUBLE) AS n_inc_sc, CAST(n_inc_nomb AS DOUBLE) AS n_inc_sc_nomb, usd_all AS usd_sc_all, usd_nomb AS usd_sc_nomb
  FROM read_parquet('%s') WHERE wallet IN (SELECT wallet FROM un)", SL))
ME <- dbGetQuery(con, sprintf("SELECT wallet AS address, CAST(%s AS DOUBLE) AS n_inc_eth, CAST(tx_total_nodc AS DOUBLE) AS tx_total, CAST(wei_total_nodc AS DOUBLE) AS wei_total
  FROM read_parquet('%s') WHERE wallet IN (SELECT wallet FROM un)", ECOL, q(ETHER)))
rank_of <- function(v, h, nz) { r <- h$rank[match(v, h$v)]; ifelse(v > 0, r, 1 + nz) }
SH <- list()
for (co in names(ROST)) {
  x <- ROST[[co]]
  ms <- MS[match(x$address, MS$address), ]; me <- ME[match(x$address, ME$address), ]
  x$n_inc_sc <- ifelse(is.na(ms$n_inc_sc), 0, ms$n_inc_sc); x$usd_sc_nomb <- ifelse(is.na(ms$usd_sc_nomb), 0, ms$usd_sc_nomb)
  x$n_inc_eth <- ifelse(is.na(me$n_inc_eth), 0, me$n_inc_eth)
  x$rank_eth <- rank_of(x$n_inc_eth, he, nE); x$rank_sc <- rank_of(x$n_inc_sc, hs, nS)
  gate(R0, sprintf("G3d %s has %d distinct valid addresses and no sentinel", co, N),
       nrow(x) == N && !anyDuplicated(x$address) && all(grepl(ADDR_RE, x$address)) && !any(x$address %in% P$sentinels))
  if (co == "mixed_ranksum") gate(R0, "the mixed roster's score is rank_eth + rank_sc for every member", all(x$score == x$rank_eth + x$rank_sc))
  write_csv_doc(x, file.path(OUT, sprintf("roster_raw_%s.csv", co)), c(
    sprintf("Roster %s before categories. score: %s.", co, switch(co, baseline = "native-Ether incidences of at least $1 (the baseline metric)",
      sc_count = "stablecoin transfer incidences of at least $1", mixed_ranksum = "rank_eth + rank_sc (lower is first)", sc_usd = "dollars at par of eligible legs, both sides, excluding zero-address legs")),
    "Window 2020-01-01 to 2025-01-01. Ranks over all addresses less the two sentinels. Units: incidences, dollars at par."))
  SH[[co]] <- data.frame(cohort = co, share_eth_incidences = sum(x$n_inc_eth) / TE, share_sc_incidences = sum(x$n_inc_sc) / TS$t, share_sc_dollars_nomb = sum(x$usd_sc_nomb) / TS$u,
    median_rank_eth = stats::median(x$rank_eth), n_rank_eth_le_1000 = sum(x$rank_eth <= 1000), n_rank_eth_le_10000 = sum(x$rank_eth <= 10000),
    median_rank_sc = stats::median(x$rank_sc), n_rank_sc_le_1000 = sum(x$rank_sc <= 1000), n_no_eth = sum(x$n_inc_eth == 0), n_no_sc = sum(x$n_inc_sc == 0), stringsAsFactors = FALSE)
}
SHD <- do.call(rbind, SH)
write_csv_doc(SHD, file.path(OUT, "roster_population_shares.csv"), c(
  sprintf("Each roster's share of eligible incidences: denominators %s Ether and %s stablecoin incidences (address sides), both less the two sentinels.", f0(TE), f0(TS$t)),
  sprintf("share_sc_dollars_nomb: denominator $%s, eligible legs both sides excluding zero-address legs. Rank columns describe the roster's members.", f0(TS$u))))
if (!is.null(REFS)) gate(R0, "the baseline holds the printed share of eligible Ether incidences", prints_as(SHD$share_eth_incidences[SHD$cohort == "baseline"], REFS$eth_share, 1e-6),
                         sprintf("%.6f vs %.6f", SHD$share_eth_incidences[SHD$cohort == "baseline"], REFS$eth_share))
write_csv_doc(data.frame(metric = c("frame", "n_eth", "n_sc", "n_both", "cut_score", "next_score", "n_at_cut"), value = c(FRAME, nE, nS, nBoth, cut_score, next_score, n_at_cut)),
              file.path(OUT, "mixed_frame.csv"), c("The mixed cohort's frame: addresses with at least one eligible incidence in either series, less the two sentinels; n_eth, n_sc, n_both count addresses. cut_score is rank_E + rank_S at rank 1,000; next_score at rank 1,001; n_at_cut the candidates tied at the cutoff."))
flush_report(R0)
cat("ALL GATES PASSED\n")
