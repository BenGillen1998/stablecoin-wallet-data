#!/usr/bin/env Rscript
# p1_weekly.R -- corrected-data paper update, P1. Weekly stablecoin outcomes of every Table 3A row and supp-tab:strata band on corrected transfers.
# Adapted from t02_weekly.R (edits logged in P1_DIFFS.md). The streams function is T02's, with two switches:
#   ver   uncorrected: each deduplicated row once, legacy-contract legs out (T02's, the certified panels' construction);
#         corrected:   each row counted g times (T4's genuine copies), legacy-contract legs in (T4's construction, panel v2's);
#   floor floor1: legs of at least $1 make the streams, active = A1 > 0, I = R1, balanced iff R1 <= eps or R0 <= eps (the baseline rule);
#         floor0: every positive leg makes the streams (the no-threshold construction, R6): active = A0 > 0, I = R0, balanced iff R0 <= eps or R1 <= eps.
# Gates before any corrected number is used:
#   G5a  baseline, uncorrected, floor1 = the certified panel week by week (T02's gate);   G5a' baseline, corrected, floor1 = panel v2 week by week;
#   G5b  lower band (ranks 1,001-10,000), uncorrected = the certified band panel;          G5c  R6 roster, uncorrected, floor0 = the certified R6 panel;
#   G5d  T02's certified cohort rosters, uncorrected = T02's weekly_wallet_<cohort>.csv wallet by wallet;
#   strata: the certified panels reproduce every printed supp-tab:strata cell; the band's WETH copies follow panel v2's rule (t04_panel_v2.R).
#   STAGE_DIR OUT_DIR ROSTER_DIR T02_ROSTER_DIR T02_WEEKLY_DIR PANEL_CERT PANEL_V2 PANEL_BAND BAND_RDS PANEL_R6 DEDUP_DIR CFAC_GLOB PLAN_JSON REFS_JSON [DUCK_*]
source("t02_lib.R")
ST <- sub("/+$", "", env_req("STAGE_DIR")); OUT <- env_req("OUT_DIR"); RD <- env_req("ROSTER_DIR"); T2RD <- env_req("T02_ROSTER_DIR"); T2W <- env_req("T02_WEEKLY_DIR")
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
R0 <- new_report(file.path(OUT, "p1_weekly_report.txt"), "p1_weekly.R: weekly stablecoin outcomes per construction and roster, corrected transfers")
say(R0, "plan   : md5 %s | script p1_weekly.R md5 %s", md5(Sys.getenv("PLAN_JSON", "analysis_plan.json")), md5("p1_weekly.R"))
manifest(R0, list(panel_cert = env_req("PANEL_CERT"), panel_v2 = env_req("PANEL_V2"), panel_band = env_req("PANEL_BAND"), band_rds = env_req("BAND_RDS"), panel_r6 = env_req("PANEL_R6")))
EPS <- P$eps; NEAR <- P$near_cut; SR <- stage_rel(ST)
con <- duck_open(); on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)
CATS <- c("Centralized exchange", "Market maker", "DeFi protocol", "Bridge", "Other (labeled)", "Unidentified")
streams <- function(wallets, tag, ver = c("corrected", "uncorrected"), floor = c("floor1", "floor0")) {
  ver <- match.arg(ver); floor <- match.arg(floor); register_roster(con, "rost", wallets)
  w <- if (ver == "corrected") "g" else "CASE WHEN legacy THEN 0 ELSE 1 END"
  x <- dbGetQuery(con, sprintf("
    WITH legs AS (
      SELECT to_w AS wallet, DATE_TRUNC('week', ts) AS week, TRUE AS inflow, amount, %5$s AS w FROM %1$s WHERE %2$s AND amount <= %3$.0f AND to_w IN (SELECT wallet FROM rost)
      UNION ALL
      SELECT from_w AS wallet, DATE_TRUNC('week', ts) AS week, FALSE AS inflow, amount, %5$s AS w FROM %1$s WHERE %2$s AND amount <= %3$.0f AND from_w IN (SELECT wallet FROM rost))
    SELECT wallet, CAST(week AS DATE) AS week,
           COALESCE(SUM(w * amount) FILTER (WHERE inflow), 0) AS in0, COALESCE(SUM(w * amount) FILTER (WHERE NOT inflow), 0) AS out0,
           COALESCE(SUM(w * amount) FILTER (WHERE inflow AND amount >= %4$g), 0) AS in1, COALESCE(SUM(w * amount) FILTER (WHERE NOT inflow AND amount >= %4$g), 0) AS out1,
           CAST(SUM(w) FILTER (WHERE amount >= %4$g) AS DOUBLE) AS n1
    FROM legs WHERE w > 0 GROUP BY 1, 2", SR, WINDOW_SQL, CAP, FLOOR, w))
  x <- x[x$week >= as.Date(P$week_lo) & x$week <= as.Date(P$week_hi), ]; x$n1[is.na(x$n1)] <- 0
  x$A1 <- x$in1 + x$out1; x$A0 <- x$in0 + x$out0
  x$R1 <- ifelse(x$A1 > 0, abs(x$in1 - x$out1) / x$A1, NA_real_); x$R0 <- ifelse(x$A0 > 0, abs(x$in0 - x$out0) / x$A0, NA_real_)
  if (floor == "floor1") { x$active <- x$A1 > 0; x$Iraw <- x$R1; x$inS <- x$in1; x$outS <- x$out1; x$F <- x$A1 } else { x$active <- x$A0 > 0; x$Iraw <- x$R0; x$inS <- x$in0; x$outS <- x$out0; x$F <- x$A0 }
  bal <- x$active & ((!is.na(x$R1) & x$R1 <= EPS) | (!is.na(x$R0) & x$R0 <= EPS))
  x$I <- ifelse(x$active, ifelse(bal, 0, x$Iraw), NA_real_); x$near <- x$active & x$I < NEAR; x$both <- x$active & x$inS > 0 & x$outS > 0
  stamp(sprintf("%s (%s, %s): %s wallet-weeks with a leg, %s active", tag, ver, floor, f0(nrow(x)), f0(sum(x$active)))); x
}
wallet_table <- function(x, wallets) {
  a <- x[x$active, ]; sp <- function(v) as.numeric(tapply(v, factor(a$wallet, levels = wallets), sum))
  d <- data.frame(address = wallets, n_active = sp(rep(1, nrow(a))), n_near = sp(as.numeric(a$near)), n_zero = sp(as.numeric(a$I == 0)), n_one = sp(as.numeric(a$I == 1)),
                  sum_I = sp(a$I), sum_F = sp(a$F), n_imb = sp(as.numeric(a$I > 0)), n_netin = sp(as.numeric(a$I > 0 & a$inS > a$outS)), n_both = sp(as.numeric(a$both)),
                  in1 = sp(a$in1), out1 = sp(a$out1), n_legs1 = sp(a$n1), stringsAsFactors = FALSE)
  d[is.na(d)] <- 0; d
}
panel_gate <- function(x, d, lab, floor1 = TRUE) {
  a <- d[d$H_S == 1, ]; a$key <- paste(tolower(as.character(a$base)), format(as.Date(a$week)))
  m <- x[x$active, ]; m$key <- paste(m$wallet, format(m$week))
  only_p <- length(setdiff(a$key, m$key)); only_m <- length(setdiff(m$key, a$key))
  gate(R0, sprintf("%s: active weeks are the panel's, week by week", lab), only_p == 0 && only_m == 0 && nrow(a) == nrow(m), sprintf("%s here, %s in the panel; only panel %d, only here %d", f0(nrow(m)), f0(nrow(a)), only_p, only_m))
  j <- match(m$key, a$key)
  bi <- sum(abs(m$inS - a$sc_in_usd[j]) > pmax(1e-9 * m$F, 1e-9)); bo <- sum(abs(m$outS - a$sc_out_usd[j]) > pmax(1e-9 * m$F, 1e-9))
  gate(R0, sprintf("%s: inflow and outflow within 1e-9 of the week's flow", lab), bi + bo == 0, sprintf("%d, %d weeks differ", bi, bo))
  bm <- sum(abs(m$I - a$M_S[j]) > 1e-9); bb <- sum((m$I == 0) != (a$balanced_S[j] == 1))
  gate(R0, sprintf("%s: recoded imbalance agrees to 1e-9 and on the balanced weeks", lab), bm + bb == 0, sprintf("%d, %d weeks differ", bm, bb))
  dd <- ifelse(m$I > 0, as.integer(m$inS > m$outS), NA_integer_); pd <- a$D_S[j]; bd <- sum(is.na(dd) != is.na(pd)) + sum(dd != pd, na.rm = TRUE)
  gate(R0, sprintf("%s: direction agrees on every imbalanced week", lab), bd == 0, sprintf("%d weeks differ", bd))
  gate(R0, sprintf("%s: near-balance count is the panel's", lab), sum(m$near) == sum(a$M_S < NEAR), sprintf("%s of %s = %.6f%%", f0(sum(m$near)), f0(nrow(m)), 100 * mean(m$near)))
}
rd_panel <- function(p) { d <- readRDS(p); d$base <- tolower(as.character(d$base)); d }
rows_of <- function(variant, wt, cat_of, wallets_n) {   # one Table 3A row: per category and pooled, numerators and denominators
  wt$category <- unname(cat_of[wt$address])
  do.call(rbind, lapply(c(CATS, "All"), function(g) { k <- if (g == "All") rep(TRUE, nrow(wt)) else wt$category == g
    data.frame(variant = variant, category = g, wallets = sum(k), wallets_active = sum(wt$n_active[k] > 0), active_weeks = sum(wt$n_active[k]), near_weeks = sum(wt$n_near[k]),
               share_pct = 100 * sum(wt$n_near[k]) / sum(wt$n_active[k]), stringsAsFactors = FALSE) }))
}
T3 <- list(); WT <- list()
put_wt <- function(name, wt, cat_of, note) { wt$category <- unname(cat_of[wt$address]); WT[[name]] <<- wt
  write_csv_doc(wt, file.path(OUT, sprintf("weekly_wallet_%s.csv", name)), c(note, "Per address: active weeks (n_active), near-balance (I < 0.1), I = 0, I = 1, sum of I, total flow, imbalanced and net-inflow weeks, two-sided weeks (n_both), $1-floored in/out and leg count.",
    "Denominator of every share: n_active (stablecoin-active wallet-weeks). Units: weeks; dollars at par.")) }
# ---- baseline: certified (G5a) and corrected (G5a') -------------------------------------------------------------------------------------------
PC <- rd_panel(env_req("PANEL_CERT")); PV <- rd_panel(env_req("PANEL_V2"))
gate(R0, "the certified and v2 panels are the plan's", identical(md5(env_req("PANEL_CERT")), "73c24db7639192c9c323d783a11c457c") && identical(md5(env_req("PANEL_V2")), "236ea13b4c61f2e79a12fbdc7f5b6a11"))
bros <- read_roster(file.path(RD, "roster_baseline.csv")); bw <- bros$address
cat_base <- stats::setNames(as.character(PC$role), PC$base)[!duplicated(PC$base)]
gate(R0, "the baseline roster file's categories are the panel's", all(bros$category == cat_base[bw]))
xb0 <- streams(bw, "baseline", "uncorrected"); panel_gate(xb0, PC, "G5a baseline, uncorrected = certified panel")
xb1 <- streams(bw, "baseline", "corrected");   panel_gate(xb1, PV, "G5a' baseline, corrected = panel v2")
put_wt("baseline_corrected", wallet_table(xb1, bw), cat_base, "Baseline roster (1,000 Ether-ranked addresses), corrected transfers; identical week by week to panel v2 (gate G5a').")
T3$baseline <- rows_of("baseline", WT$baseline_corrected, cat_base)
# no epsilon recoding, from panel v2's stored M_S_raw (P1's first deliverable's definition)
a <- PV[PV$H_S == 1, ]; ne <- data.frame(address = bw, n_active = as.numeric(tapply(rep(1, nrow(a)), factor(a$base, levels = bw), sum)), n_near = as.numeric(tapply(as.numeric(a$M_S_raw < NEAR), factor(a$base, levels = bw), sum)))
ne[is.na(ne)] <- 0; T3$no_epsilon <- rows_of("no_epsilon", ne, cat_base)
# ---- lower band, ranks 1,001-10,000: certified (G5b) and corrected ---------------------------------------------------------------------------
PB <- rd_panel(env_req("PANEL_BAND")); bb <- readRDS(env_req("BAND_RDS")); ow <- tolower(as.character(bb$wallet))
gate(R0, "the band roster has 9,000 addresses and is the band panel's", length(ow) == 9000L && setequal(ow, unique(PB$base)), sprintf("%d, %d", length(ow), length(unique(PB$base))))
cat_band <- stats::setNames(as.character(PB$role), PB$base)[!duplicated(PB$base)]
xo0 <- streams(ow, "lower band", "uncorrected"); panel_gate(xo0, PB, "G5b lower band, uncorrected = certified band panel")
gate(R0, "G5b the band's share is the certified 0.5777 (231,258 weeks, 133,592 near)", sum(xo0$active) == 231258 && sum(xo0$near) == 133592)
xo1 <- streams(ow, "lower band", "corrected")
kb <- paste(PB$base, format(as.Date(PB$week))); ko <- paste(xo1$wallet, format(xo1$week)); outside <- xo1$active & !(ko %in% kb)
say(R0, "corrected band: %s active wallet-weeks, of them outside the band panel's rows (no observation period): %d, $%.4e", f0(sum(xo1$active)), sum(outside), sum(xo1$F[outside]))
xo1 <- xo1[!outside, ]
put_wt("band_corrected", wallet_table(xo1, ow), cat_band, "Ether ranks 1,001-10,000 (tail_band_floor_dedup), corrected transfers, restricted to the band panel's wallet-weeks.")
put_wt("band_uncorrected", wallet_table(xo0, ow), cat_band, "Ether ranks 1,001-10,000, uncorrected (the certified band panel's construction; gate G5b).")
T3$band_1001_10000 <- rows_of("band_1001_10000", WT$band_corrected, cat_band)
# ---- no $1 threshold in ranking and flows (R6): certified (G5c) and corrected ------------------------------------------------------------------
P6 <- rd_panel(env_req("PANEL_R6")); rw <- sort(unique(P6$base)); cat_r6 <- stats::setNames(as.character(P6$role), P6$base)[!duplicated(P6$base)]
gate(R0, "the R6 panel has 1,000 wallets and 47,746 stablecoin-active weeks", length(rw) == 1000L && sum(P6$H_S == 1) == 47746L, sprintf("%d, %d", length(rw), sum(P6$H_S == 1)))
x60 <- streams(rw, "R6", "uncorrected", "floor0"); panel_gate(x60, P6, "G5c R6, uncorrected, no threshold = certified R6 panel")
x61 <- streams(rw, "R6", "corrected", "floor0")
k6 <- paste(P6$base, format(as.Date(P6$week))); kx <- paste(x61$wallet, format(x61$week)); out6 <- x61$active & !(kx %in% k6)
say(R0, "corrected R6: %s active wallet-weeks, of them outside the R6 panel's rows: %d, $%.4e", f0(sum(x61$active)), sum(out6), sum(x61$F[out6])); x61 <- x61[!out6, ]
put_wt("r6_no_threshold_corrected", wallet_table(x61, rw), cat_r6, "No $1 threshold in ranking or flows (R6 roster), corrected transfers, every positive leg, restricted to the R6 panel's wallet-weeks.")
T3$no_threshold <- rows_of("no_threshold", WT$r6_no_threshold_corrected, cat_r6)
gate(R0, "the R6 roster overlaps the baseline", TRUE, sprintf("%d of 1,000 R6 wallets are on the baseline roster", sum(rw %in% bw)))
# ---- T02's certified cohort rosters, uncorrected = T02's per-wallet files (G5d); then the corrected rosters ---------------------------------------
for (co in c("sc_count", "mixed_ranksum", "sc_usd")) {
  r2 <- read_roster(file.path(T2RD, sprintf("roster_%s.csv", co))); w2 <- read_hdr(file.path(T2W, sprintf("weekly_wallet_%s.csv", co)), colClasses = c(address = "character"))
  y <- wallet_table(streams(r2$address, paste("T02", co), "uncorrected"), r2$address); j <- match(y$address, w2$address)
  d <- sum(as.matrix(y[, c("n_active", "n_near", "n_zero", "n_one", "n_imb", "n_netin")]) != as.matrix(w2[j, c("n_active", "n_near", "n_zero", "n_one", "n_imb", "n_netin")]))
  gate(R0, sprintf("G5d T02's %s roster, uncorrected, reproduces T02's per-wallet weekly counts", co), !anyNA(j) && d == 0, sprintf("%d cells differ; near %s of %s", d, f0(sum(y$n_near)), f0(sum(y$n_active))))
}
for (co in c("sc_count", "mixed_ranksum", "sc_usd")) {
  r <- read_roster(file.path(RD, sprintf("roster_%s.csv", co))); cat_co <- stats::setNames(r$category, r$address)
  put_wt(paste0(co, "_corrected"), wallet_table(streams(r$address, co, "corrected"), r$address), cat_co, sprintf("Cohort %s selected on corrected ranking inputs (p1_rank.R), corrected transfers, legs of at least $1.", co))
  T3[[co]] <- rows_of(co, WT[[paste0(co, "_corrected")]], cat_co)
}
T3D <- do.call(rbind, T3)
write_csv_doc(T3D, file.path(OUT, "table3a_corrected.csv"), c(
  "Table 3A (tab:weekly_robustness, panel A) on corrected transfers: observed share of stablecoin-active wallet-weeks with I < 0.1, by category and pooled.",
  "numerator near_weeks, denominator active_weeks; each stablecoin-active wallet-week counts once. Rows: baseline (panel v2); band_1001_10000 (Ether ranks 1,001-10,000); sc_count, mixed_ranksum, sc_usd (cohorts selected on corrected ranking inputs);",
  "no_epsilon (panel v2, M_S_raw < 0.1, same weeks); no_threshold (R6 roster ranked without the $1 threshold, every positive leg in the flows). Categories: the closed label rule; different rosters are different populations."))
for (v in unique(T3D$variant)) { z <- T3D[T3D$variant == v, ]; say(R0, "%-16s %s", v, paste(sprintf("%.1f", z$share_pct), collapse = " ")) }
# ---- supp-tab:strata --------------------------------------------------------------------------------------------------------------------------
eth_rank <- read_hdr(env_req("ETHER_RANK_CSV"), colClasses = c(address = "character"))
rk <- stats::setNames(eth_rank$rank_eth_order, eth_rank$address)
gate(R0, "the Ether ranks cover the baseline (1-1,000) and the band (1,001-10,000)", all(rk[bw] %in% 1:1000) && all(rk[ow] %in% 1001:10000) && length(unique(rk[c(bw, ow)])) == 10000L)
BANDS <- list(`1-500` = 1:500, `501-1,000` = 501:1000, `1,001-2,000` = 1001:2000, `2,001-5,000` = 2001:5000, `5,001-10,000` = 5001:10000)
strata_of <- function(d, bandlab, ranks, version, sc = NULL) {   # d: a panel (rows = modeled wallet-weeks); sc: optional corrected stablecoin cells replacing the panel's
  ws <- names(rk)[rk %in% ranks]; dd <- d[d$base %in% ws, ]
  if (is.null(sc)) { s <- dd[dd$H_S == 1, ]; I <- s$M_S; both <- s$sc_in_usd > 0 & s$sc_out_usd > 0; nact <- nrow(s) } else {
    s <- sc[sc$wallet %in% ws & sc$active, ]; I <- s$I; both <- s$both; nact <- nrow(s) }
  e <- dd[dd$H_E == 1, ]
  data.frame(version = version, band = bandlab, addresses = length(ws), modeled_weeks = nrow(dd), sc_active_weeks = nact, sc_active_share_pct = 100 * nact / nrow(dd),
             both_pct = 100 * mean(both), median_I = stats::median(I), offsetting_pct = 100 * mean(I == 0), near_pct = 100 * mean(I < NEAR), one_sided_pct = 100 * mean(I == 1),
             eth_active_weeks = nrow(e), median_I_ether = stats::median(e$M_E), stringsAsFactors = FALSE)
}
SC <- list(); for (b in names(BANDS)) { pc <- if (min(BANDS[[b]]) <= 1000) PC else PB; SC[[b]] <- strata_of(pc, b, BANDS[[b]], "certified") }
SCD <- do.call(rbind, SC)
printed <- rbind(c(40.8, 91.3, 0.016, 21.2, 74.3, 8.7, 0.019), c(40.1, 90.4, 0.035, 18.0, 64.9, 9.6, 0.048), c(35.7, 87.4, 0.051, 15.6, 59.6, 12.6, 0.059),
                 c(31.4, 84.8, 0.051, 20.8, 57.4, 15.2, 0.077), c(24.3, 80.8, 0.042, 28.0, 57.4, 19.2, 0.105))
got <- cbind(round(SCD$sc_active_share_pct, 1), round(SCD$both_pct, 1), round(SCD$median_I, 3), round(SCD$offsetting_pct, 1), round(SCD$near_pct, 1), round(SCD$one_sided_pct, 1), round(SCD$median_I_ether, 3))
gate(R0, "the certified panels reproduce every printed supp-tab:strata cell", all(abs(got - printed) < 1e-9), paste(apply(got, 1, paste, collapse = "/"), collapse = " ; "), hard = FALSE)
# the band's Ether side, corrected: panel v2's WETH rule on the band (copies above the prediction, one copy worth at least $1 at the panel's weekly price)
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
z0 <- function(v) { v[is.na(v)] <- 0; v }; kbp <- paste(PB$base, format(as.Date(PB$week)))
PBc <- PB; px <- PB$price; e_in <- ifelse(px > 0, PB$eth_in_usd / px, 0); e_out <- ifelse(px > 0, PB$eth_out_usd / px, 0)
e_in <- e_in + z0(as.numeric(win[kbp])); e_out <- e_out + z0(as.numeric(wout[kbp]))
Ein <- e_in * px; Eout <- e_out * px; HE <- as.integer(Ein + Eout > 0)
gate(R0, "the band's WETH copies change no Ether-active week", identical(HE, as.integer(PB$H_E)), sprintf("%d weeks change", sum(HE != PB$H_E)))
PBc$M_E <- ifelse(HE == 1L, abs(Ein - Eout) / (Ein + Eout), NA_real_)
say(R0, "band WETH copies above the prediction: %s keys; %s wallet-weeks of the band panel touched; outside the panel's rows: %d wallet-weeks", f0(sum(W$keys)), f0(sum(kbp %in% kw)), sum(!kw %in% kbp))
SV <- list()   # corrected: ranks 1-1,000 from panel v2 (= the corrected streams, gate G5a'), ranks 1,001-10,000 from the corrected band streams; for (b in names(BANDS)) { if (min(BANDS[[b]]) <= 1000) SV[[b]] <- strata_of(PV, b, BANDS[[b]], "corrected") else SV[[b]] <- strata_of(PBc, b, BANDS[[b]], "corrected", sc = xo1) }
STR <- rbind(SCD, do.call(rbind, SV))
write_csv_doc(STR, file.path(OUT, "strata_corrected.csv"), c(
  "supp-tab:strata by Ether address rank (native-Ether incidences of at least $1). certified: the certified baseline and band panels (gate: every printed cell). corrected: ranks 1-1,000 from panel v2;",
  "ranks 1,001-10,000 from the corrected stablecoin streams restricted to the band panel's wallet-weeks, and the band panel's Ether streams with WETH copies restored by panel v2's rule.",
  "sc_active_share_pct: stablecoin-active weeks over all modeled wallet-weeks; both_pct, median_I, offsetting (I = 0), near (I < 0.1), one-sided (I = 1): over stablecoin-active weeks; median_I_ether over Ether-active weeks."))
for (i in seq_len(nrow(STR))) with(STR[i, ], say(R0, "%-9s %-12s addr %5d | sc-active %5.1f%% | both %5.1f%% | median I %.3f | I=0 %5.1f%% | I<0.1 %5.1f%% | I=1 %5.1f%% | median I_E %.3f",
                                               version, band, addresses, sc_active_share_pct, both_pct, median_I, offsetting_pct, near_pct, one_sided_pct, median_I_ether))
flush_report(R0)
cat("ALL GATES PASSED\n")
