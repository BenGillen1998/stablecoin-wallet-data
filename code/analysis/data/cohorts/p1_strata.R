#!/usr/bin/env Rscript
# p1_strata.R -- corrected-data paper update, P1. The CORRECTED supp-tab:strata rows. p1_weekly.R (job 13822898, md5 06f3e1e5) computed and gated the certified
# strata and everything else, but an edit had commented out its corrected-strata loop (a trailing # comment swallowed the loop on the same line; P1_DIFFS.md).
# This script recomputes exactly that part with p1_weekly.R's own functions and definitions, and gates its corrected band cells against p1_weekly.R's
# per-wallet output (weekly_wallet_band_corrected.csv) and its certified strata against every printed cell.
#   STAGE_DIR OUT_DIR WEEKLY_DIR PANEL_CERT PANEL_V2 PANEL_BAND BAND_RDS ETHER_RANK_CSV DEDUP_DIR CFAC_GLOB PLAN_JSON [DUCK_*]
source("t02_lib.R")
ST <- sub("/+$", "", env_req("STAGE_DIR")); OUT <- env_req("OUT_DIR"); WD <- env_req("WEEKLY_DIR"); dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
R0 <- new_report(file.path(OUT, "p1_strata_report.txt"), "p1_strata.R: supp-tab:strata on corrected transfers")
say(R0, "script p1_strata.R md5 %s | plan md5 %s", md5("p1_strata.R"), md5(Sys.getenv("PLAN_JSON", "analysis_plan.json")))
manifest(R0, list(panel_cert = env_req("PANEL_CERT"), panel_v2 = env_req("PANEL_V2"), panel_band = env_req("PANEL_BAND"), band_rds = env_req("BAND_RDS"), ether_rank = env_req("ETHER_RANK_CSV"),
                  weekly_wallet_band_corrected = file.path(WD, "weekly_wallet_band_corrected.csv")))
EPS <- P$eps; NEAR <- P$near_cut; SR <- stage_rel(ST); con <- duck_open(); on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)
# ---- p1_weekly.R's streams(), corrected and floor1 only (the band's construction)
streams <- function(wallets) {
  register_roster(con, "rost", wallets)
  x <- dbGetQuery(con, sprintf("
    WITH legs AS (
      SELECT to_w AS wallet, DATE_TRUNC('week', ts) AS week, TRUE AS inflow, amount, g AS w FROM %1$s WHERE %2$s AND amount <= %3$.0f AND to_w IN (SELECT wallet FROM rost)
      UNION ALL
      SELECT from_w AS wallet, DATE_TRUNC('week', ts) AS week, FALSE AS inflow, amount, g AS w FROM %1$s WHERE %2$s AND amount <= %3$.0f AND from_w IN (SELECT wallet FROM rost))
    SELECT wallet, CAST(week AS DATE) AS week,
           COALESCE(SUM(w * amount) FILTER (WHERE inflow), 0) AS in0, COALESCE(SUM(w * amount) FILTER (WHERE NOT inflow), 0) AS out0,
           COALESCE(SUM(w * amount) FILTER (WHERE inflow AND amount >= %4$g), 0) AS in1, COALESCE(SUM(w * amount) FILTER (WHERE NOT inflow AND amount >= %4$g), 0) AS out1
    FROM legs WHERE w > 0 GROUP BY 1, 2", SR, WINDOW_SQL, CAP, FLOOR))
  x <- x[x$week >= as.Date(P$week_lo) & x$week <= as.Date(P$week_hi), ]
  x$A1 <- x$in1 + x$out1; x$A0 <- x$in0 + x$out0
  x$R1 <- ifelse(x$A1 > 0, abs(x$in1 - x$out1) / x$A1, NA_real_); x$R0 <- ifelse(x$A0 > 0, abs(x$in0 - x$out0) / x$A0, NA_real_)
  x$active <- x$A1 > 0; bal <- x$active & ((!is.na(x$R1) & x$R1 <= EPS) | (!is.na(x$R0) & x$R0 <= EPS))
  x$I <- ifelse(x$active, ifelse(bal, 0, x$R1), NA_real_); x$both <- x$active & x$in1 > 0 & x$out1 > 0; x
}
rd_panel <- function(p) { d <- readRDS(p); d$base <- tolower(as.character(d$base)); d }
PC <- rd_panel(env_req("PANEL_CERT")); PV <- rd_panel(env_req("PANEL_V2")); PB <- rd_panel(env_req("PANEL_BAND"))
gate(R0, "the panels are the pinned ones", md5(env_req("PANEL_CERT")) == "73c24db7639192c9c323d783a11c457c" && md5(env_req("PANEL_V2")) == "236ea13b4c61f2e79a12fbdc7f5b6a11" && md5(env_req("PANEL_BAND")) == "aee71b1f18909898686affa40adb9875")
bb <- readRDS(env_req("BAND_RDS")); ow <- tolower(as.character(bb$wallet))
xo1 <- streams(ow); kb <- paste(PB$base, format(as.Date(PB$week))); ko <- paste(xo1$wallet, format(xo1$week)); outside <- xo1$active & !(ko %in% kb)
gate(R0, "no corrected band cell falls outside the band panel's wallet-weeks", sum(outside) == 0, sprintf("%d", sum(outside))); xo1 <- xo1[!outside, ]
# consistency with p1_weekly.R's per-wallet output for the same construction
wb <- read_hdr(file.path(WD, "weekly_wallet_band_corrected.csv"), colClasses = c(address = "character"))
a <- xo1[xo1$active, ]; na <- tapply(rep(1, nrow(a)), factor(a$wallet, levels = wb$address), sum); nn <- tapply(as.numeric(a$I < NEAR), factor(a$wallet, levels = wb$address), sum)
nz <- tapply(as.numeric(a$I == 0), factor(a$wallet, levels = wb$address), sum); nb <- tapply(as.numeric(a$both), factor(a$wallet, levels = wb$address), sum)
z0 <- function(v) { v <- as.numeric(v); v[is.na(v)] <- 0; v }
gate(R0, "the band cells reproduce p1_weekly.R's weekly_wallet_band_corrected.csv wallet by wallet (active, near, I = 0, two-sided)",
     all(z0(na) == wb$n_active) && all(z0(nn) == wb$n_near) && all(z0(nz) == wb$n_zero) && all(z0(nb) == wb$n_both), sprintf("%s active, %s near", f0(sum(wb$n_active)), f0(sum(wb$n_near))))
dbExecute(con, "PRAGMA threads=4;"); duckdb_register(con, "cells_df", xo1[, c("wallet", "week", "in0", "out0", "in1", "out1", "active", "I", "both")], overwrite = TRUE)
dbExecute(con, sprintf("COPY (SELECT * FROM cells_df ORDER BY wallet, week) TO '%s' (FORMAT PARQUET, COMPRESSION ZSTD)", q(file.path(OUT, "band_cells_corrected.parquet"))))
dbExecute(con, sprintf("PRAGMA threads=%d;", as.integer(Sys.getenv("DUCK_THREADS", "8"))))
# ---- the band's Ether side, corrected: panel v2's WETH rule (as in p1_weekly.R)
SRC <- sprintf("read_parquet('%s', hive_partitioning = false)", q(file.path(env_req("DEDUP_DIR"), "ym=*", "part.parquet")))
dbExecute(con, sprintf("CREATE OR REPLACE TEMP TABLE cbig AS SELECT a, CAST(c AS BIGINT) AS c FROM read_parquet('%s') WHERE c > 1", q(env_req("CFAC_GLOB"))))
register_roster(con, "band", ow); pw <- unique(data.frame(week = as.Date(PB$week), px = as.numeric(PB$price)))
gate(R0, "the band panel carries one price per week", !anyDuplicated(pw$week), sprintf("%d weeks", nrow(pw))); duckdb_register(con, "px", pw, overwrite = TRUE)
W <- dbGetQuery(con, sprintf("WITH e AS (SELECT CAST(date_trunc('week', CAST(e.block_timestamp AS TIMESTAMP)) AS DATE) AS week, lower(e.erc20_from) AS f, lower(e.erc20_to) AS t,
      TRY_CAST(e.raw_value AS DOUBLE) / 1e18 AS eth, CAST(e.multiplicity AS BIGINT) AS m, hash(e.erc20_from) AS fh, hash(e.erc20_to) AS th
    FROM %s e WHERE e.token_address = '0xc02aaa39b223fe8d0a0e5c4f27ead9083c756cc2' AND e.multiplicity > 1 AND e.block_timestamp >= TIMESTAMP '2020-01-06' AND e.block_timestamp < TIMESTAMP '2025-01-01'
      AND COALESCE(TRY_CAST(e.raw_value AS DOUBLE), 0) > 0 AND lower(e.erc20_from) <> lower(e.erc20_to) AND (lower(e.erc20_from) IN (SELECT wallet FROM band) OR lower(e.erc20_to) IN (SELECT wallet FROM band))),
  x AS (SELECT e.*, COALESCE(cf.c, 1) * COALESCE(ct.c, 1) AS p FROM e LEFT JOIN cbig cf ON cf.a = e.fh LEFT JOIN cbig ct ON ct.a = e.th),
  y AS (SELECT x.*, (m // p - 1) AS extra_n, px.px FROM x LEFT JOIN px ON px.week = x.week WHERE m > p AND m %% p = 0)
  SELECT t AS wallet, week, 1 AS dir, SUM(extra_n * eth) FILTER (WHERE eth * px >= 1) AS eth_extra1, COUNT(*) AS keys FROM y WHERE t IN (SELECT wallet FROM band) GROUP BY 1, 2
  UNION ALL SELECT f, week, -1, SUM(extra_n * eth) FILTER (WHERE eth * px >= 1), COUNT(*) FROM y WHERE f IN (SELECT wallet FROM band) GROUP BY 1, 2", SRC))
W$eth_extra1[is.na(W$eth_extra1)] <- 0; kw <- paste(W$wallet, format(as.Date(W$week)))
win <- tapply(W$eth_extra1[W$dir == 1], kw[W$dir == 1], sum); wout <- tapply(W$eth_extra1[W$dir == -1], kw[W$dir == -1], sum)
px <- PB$price; e_in <- ifelse(px > 0, PB$eth_in_usd / px, 0) + z0(win[kb]); e_out <- ifelse(px > 0, PB$eth_out_usd / px, 0) + z0(wout[kb])
Ein <- e_in * px; Eout <- e_out * px; HE <- as.integer(Ein + Eout > 0)
gate(R0, "the band's WETH copies change no Ether-active week", identical(HE, as.integer(PB$H_E)), sprintf("%d weeks change", sum(HE != PB$H_E)))
PBc <- PB; PBc$M_E <- ifelse(HE == 1L, abs(Ein - Eout) / (Ein + Eout), NA_real_)
say(R0, "band WETH copies above the prediction: %s keys; %s band panel wallet-weeks touched; %d wallet-weeks outside the panel's rows (after its last week); max |M_E change| %.4g",
    f0(sum(W$keys)), f0(sum(kb %in% kw)), sum(!kw %in% kb), max(abs(PBc$M_E - PB$M_E), na.rm = TRUE))
# ---- the strata, certified (gate: every printed cell) and corrected
er <- read_hdr(env_req("ETHER_RANK_CSV"), colClasses = c(address = "character")); rk <- stats::setNames(er$rank_eth_order, er$address)
bw <- unique(PC$base); gate(R0, "the Ether ranks cover the baseline (1-1,000) and the band (1,001-10,000)", all(rk[bw] %in% 1:1000) && all(rk[ow] %in% 1001:10000))
BANDS <- list(`1-500` = 1:500, `501-1,000` = 501:1000, `1,001-2,000` = 1001:2000, `2,001-5,000` = 2001:5000, `5,001-10,000` = 5001:10000)
strata_of <- function(d, bandlab, ranks, version, sc = NULL) {
  ws <- names(rk)[rk %in% ranks]; dd <- d[d$base %in% ws, ]
  if (is.null(sc)) { s <- dd[dd$H_S == 1, ]; I <- s$M_S; both <- s$sc_in_usd > 0 & s$sc_out_usd > 0; nact <- nrow(s) } else { s <- sc[sc$wallet %in% ws & sc$active, ]; I <- s$I; both <- s$both; nact <- nrow(s) }
  e <- dd[dd$H_E == 1, ]
  data.frame(version = version, band = bandlab, addresses = length(ws), modeled_weeks = nrow(dd), sc_active_weeks = nact, sc_active_share_pct = 100 * nact / nrow(dd),
             both_pct = 100 * mean(both), median_I = stats::median(I), offsetting_pct = 100 * mean(I == 0), near_pct = 100 * mean(I < NEAR), one_sided_pct = 100 * mean(I == 1),
             eth_active_weeks = nrow(e), median_I_ether = stats::median(e$M_E), stringsAsFactors = FALSE)
}
SC <- list(); SV <- list()
for (b in names(BANDS)) {
  low <- min(BANDS[[b]]) <= 1000
  SC[[b]] <- strata_of(if (low) PC else PB, b, BANDS[[b]], "certified")
  SV[[b]] <- if (low) strata_of(PV, b, BANDS[[b]], "corrected") else strata_of(PBc, b, BANDS[[b]], "corrected", sc = xo1)
}
SCD <- do.call(rbind, SC); SVD <- do.call(rbind, SV)
printed <- rbind(c(40.8, 91.3, 0.016, 21.2, 74.3, 8.7, 0.019), c(40.1, 90.4, 0.035, 18.0, 64.9, 9.6, 0.048), c(35.7, 87.4, 0.051, 15.6, 59.6, 12.6, 0.059),
                 c(31.4, 84.8, 0.051, 20.8, 57.4, 15.2, 0.077), c(24.3, 80.8, 0.042, 28.0, 57.4, 19.2, 0.105))
got <- cbind(round(SCD$sc_active_share_pct, 1), round(SCD$both_pct, 1), round(SCD$median_I, 3), round(SCD$offsetting_pct, 1), round(SCD$near_pct, 1), round(SCD$one_sided_pct, 1), round(SCD$median_I_ether, 3))
gate(R0, "the certified panels reproduce every printed supp-tab:strata cell", all(abs(got - printed) < 1e-9))
gate(R0, "corrected rows: five bands, 10,000 addresses, modeled weeks unchanged", nrow(SVD) == 5L && sum(SVD$addresses) == 10000L && all(SVD$modeled_weeks == SCD$modeled_weeks))
STR <- rbind(SCD, SVD)
write_csv_doc(STR, file.path(OUT, "strata_corrected.csv"), c(
  "supp-tab:strata by Ether address rank (native-Ether incidences of at least $1). certified: the certified baseline and band panels (gate: every printed cell). corrected: ranks 1-1,000 from panel v2;",
  "ranks 1,001-10,000 from the corrected stablecoin streams restricted to the band panel's wallet-weeks, and the band panel's Ether streams with WETH copies restored by panel v2's rule.",
  "sc_active_share_pct: stablecoin-active weeks over all modeled wallet-weeks; both_pct, median_I, offsetting (I = 0), near (I < 0.1), one-sided (I = 1): over stablecoin-active weeks; median_I_ether over Ether-active weeks."))
for (i in seq_len(nrow(STR))) with(STR[i, ], say(R0, "%-9s %-12s addr %5d | sc-active %5.1f%% | both %5.1f%% | median I %.3f | I=0 %5.1f%% | I<0.1 %5.1f%% | I=1 %5.1f%% | median I_E %.3f",
                                               version, band, addresses, sc_active_share_pct, both_pct, median_I, offsetting_pct, near_pct, one_sided_pct, median_I_ether))
flush_report(R0)
cat("ALL GATES PASSED\n")
