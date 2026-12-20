#!/usr/bin/env Rscript
# t02_weekly.R -- the weekly stablecoin outcomes (E1) of each roster, from the stage, with the panel's definitions.
#   STAGE_DIR OUT_DIR ROSTER_DIR PANEL_BASELINE PANEL_BAND BAND_RDS PLAN_JSON REFS_JSON [DUCK_*]
# Baseline and lower band are read against their certified panels first (G5a, G5b). The three new cohorts are computed by
# the same function, after those gates, in the same run. Per roster:
#   cells_<cohort>.parquet           one row per wallet-week with any leg on the grid
#   weekly_wallet_<cohort>.csv       per address: active weeks, near-balance weeks, I = 0, I = 1, sum I, total flow, ...
# and weekly_summary.csv over all rosters: overall, by category, by year, by overlap with the baseline roster.
# Self-transfers count on both sides, as in the panel. Legs above the plan's cap are removed (zero on the baseline: G5a).
source("t02_lib.R")
ST <- sub("/+$", "", env_req("STAGE_DIR")); OUT <- env_req("OUT_DIR"); RD <- env_req("ROSTER_DIR")
PB <- env_req("PANEL_BASELINE"); PD <- env_req("PANEL_BAND"); BAND <- env_req("BAND_RDS")
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
R0 <- new_report(file.path(OUT, "weekly_report.txt"), "t02_weekly.R: weekly stablecoin outcomes per roster")
say(R0, "plan   : md5 %s | script t02_weekly.R md5 %s", md5(Sys.getenv("PLAN_JSON", "analysis_plan.json")), md5("t02_weekly.R"))
EPS <- P$eps; NEAR <- P$near_cut
SR <- stage_rel(ST)
con <- duck_open(); on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)

streams <- function(wallets, tag) {
  register_roster(con, "rost", wallets)
  x <- dbGetQuery(con, sprintf("
    WITH legs AS (
      SELECT to_w AS wallet, DATE_TRUNC('week', ts) AS week, TRUE AS inflow, amount FROM %1$s
        WHERE %2$s AND amount <= %3$.0f AND to_w IN (SELECT wallet FROM rost)
      UNION ALL
      SELECT from_w AS wallet, DATE_TRUNC('week', ts) AS week, FALSE AS inflow, amount FROM %1$s
        WHERE %2$s AND amount <= %3$.0f AND from_w IN (SELECT wallet FROM rost)
    )
    SELECT wallet, CAST(week AS DATE) AS week,
           COALESCE(SUM(amount) FILTER (WHERE inflow), 0) AS in0,
           COALESCE(SUM(amount) FILTER (WHERE NOT inflow), 0) AS out0,
           COALESCE(SUM(amount) FILTER (WHERE inflow AND amount >= %4$g), 0) AS in1,
           COALESCE(SUM(amount) FILTER (WHERE NOT inflow AND amount >= %4$g), 0) AS out1,
           CAST(COUNT(*) FILTER (WHERE amount >= %4$g) AS DOUBLE) AS n1
    FROM legs GROUP BY 1, 2", SR, WINDOW_SQL, CAP, FLOOR))
  x <- x[x$week >= as.Date(P$week_lo) & x$week <= as.Date(P$week_hi), ]
  x$A1 <- x$in1 + x$out1; x$A0 <- x$in0 + x$out0
  x$active <- x$A1 > 0
  x$R1 <- ifelse(x$active, abs(x$in1 - x$out1) / x$A1, NA_real_)
  x$R0 <- ifelse(x$A0 > 0, abs(x$in0 - x$out0) / x$A0, NA_real_)
  bal <- x$active & (x$R1 <= EPS | (!is.na(x$R0) & x$R0 <= EPS))
  x$I <- ifelse(x$active, ifelse(bal, 0, x$R1), NA_real_)
  x$near <- x$active & x$I < NEAR
  stamp(sprintf("%s: %s wallet-weeks with a leg, %s active", tag, f0(nrow(x)), f0(sum(x$active))))
  x
}
wallet_table <- function(x, wallets) {
  a <- x[x$active, ]
  sp <- function(v) tapply(v, factor(a$wallet, levels = wallets), sum)
  d <- data.frame(address = wallets, n_active = as.numeric(sp(rep(1, nrow(a)))), n_near = as.numeric(sp(as.numeric(a$near))),
                  n_zero = as.numeric(sp(as.numeric(a$I == 0))), n_one = as.numeric(sp(as.numeric(a$I == 1))),
                  sum_I = as.numeric(sp(a$I)), sum_F = as.numeric(sp(a$A1)),
                  n_imb = as.numeric(sp(as.numeric(a$I > 0))), n_netin = as.numeric(sp(as.numeric(a$I > 0 & a$in1 > a$out1))),
                  in1 = as.numeric(sp(a$in1)), out1 = as.numeric(sp(a$out1)), n_legs1 = as.numeric(sp(a$n1)), stringsAsFactors = FALSE)
  d[is.na(d)] <- 0
  d
}
panel_gate <- function(x, panel, lab, want_active, want_near) {
  d <- readRDS(panel); pm <- md5(panel)
  say(R0, "%s panel: %s md5 %s | %s rows", lab, panel, pm, f0(nrow(d)))
  a <- d[d$H_S == 1, c("base", "week", "sc_in_usd", "sc_out_usd", "M_S", "balanced_S", "D_S")]
  a$key <- paste(tolower(as.character(a$base)), format(as.Date(a$week)))
  m <- x[x$active, ]; m$key <- paste(m$wallet, format(m$week))
  only_p <- length(setdiff(a$key, m$key)); only_m <- length(setdiff(m$key, a$key))
  gate(R0, sprintf("%s active weeks are the panel's, week by week", lab), only_p == 0 && only_m == 0 && nrow(a) == nrow(m),
       sprintf("%s here, %s in the panel; only panel %d, only here %d", f0(nrow(m)), f0(nrow(a)), only_p, only_m))
  j <- match(m$key, a$key)
  bi <- sum(abs(m$in1 - a$sc_in_usd[j]) > pmax(1e-9 * m$A1, 1e-9)); bo <- sum(abs(m$out1 - a$sc_out_usd[j]) > pmax(1e-9 * m$A1, 1e-9))
  gate(R0, sprintf("%s inflow and outflow within 1e-9 of the week's flow", lab), bi + bo == 0, sprintf("%d, %d weeks differ", bi, bo))
  bm <- sum(abs(m$I - a$M_S[j]) > 1e-9); bb <- sum((m$I == 0) != (a$balanced_S[j] == 1))
  gate(R0, sprintf("%s recoded imbalance agrees to 1e-9 and on the balanced weeks", lab), bm + bb == 0, sprintf("%d, %d weeks differ", bm, bb))
  dd <- ifelse(m$I > 0, as.integer(m$in1 > m$out1), NA_integer_); pd <- a$D_S[j]
  bd <- sum(is.na(dd) != is.na(pd)) + sum(dd != pd, na.rm = TRUE)
  gate(R0, sprintf("%s direction agrees on every imbalanced week", lab), bd == 0, sprintf("%d weeks differ", bd))
  n_near_p <- sum(a$M_S < NEAR); share_p <- n_near_p / nrow(a)
  gate(R0, sprintf("%s near-balance count and share match the panel and the printed numbers", lab),
       sum(m$near) == n_near_p && sum(m$near) == want_near && nrow(m) == want_active,
       sprintf("%s of %s = %.15f (panel %s = %.15f; printed %s of %s)", f0(sum(m$near)), f0(nrow(m)), sum(m$near) / nrow(m), f0(n_near_p), share_p, f0(want_near), f0(want_active)))
  gate(R0, sprintf("%s median and mean imbalance match the panel", lab), abs(stats::median(m$I) - stats::median(a$M_S)) <= 1e-12 && abs(mean(m$I) - mean(a$M_S)) <= 1e-12,
       sprintf("median %.6f, mean %.6f", stats::median(m$I), mean(m$I)))
  list(role = stats::setNames(as.character(d$role), tolower(as.character(d$base))))
}
# ---- G5a, G5b --------------------------------------------------------------------------------------------------------
cohorts <- c("baseline", "sc_count", "mixed_ranksum", "sc_usd")
ROS <- lapply(cohorts, function(co) read_roster(file.path(RD, sprintf("roster_%s.csv", co)))); names(ROS) <- cohorts
CELLS <- list()
CELLS$baseline <- streams(ROS$baseline$address, "baseline")
panel_gate(CELLS$baseline, PB, "G5a baseline", REFS$base_active, REFS$base_near)
gate(R0, "G5a the near-balance share is the certified number to 1e-12", abs(sum(CELLS$baseline$near) / sum(CELLS$baseline$active) - REFS$base_share) <= 1e-12,
     sprintf("%.15f", sum(CELLS$baseline$near) / sum(CELLS$baseline$active)))
bb <- readRDS(BAND); bw <- tolower(as.character(bb$wallet))
BC <- streams(bw, "lower band")
pinfo <- panel_gate(BC, PD, "G5b lower band", REFS$band_active, REFS$band_near)
gate(R0, "G5b the share prints as the certified number", prints_as(sum(BC$near) / sum(BC$active), REFS$band_share_4dp, 1e-4), sprintf("%.6f vs %.4f", sum(BC$near) / sum(BC$active), REFS$band_share_4dp))
bwt <- wallet_table(BC, bw); bwt$category <- unname(pinfo$role[bwt$address])
write_csv_doc(bwt, file.path(OUT, "weekly_wallet_lower_band.csv"), c(
  "Lower-rank band (Ether ranks 1,001-10,000), used only as a gate on this script. Denominator of shares: n_active. Units: weeks; dollars at par."))
rm(BC); invisible(gc(FALSE))
# ---- every roster, by the same function ----------------------------------------------------------------------------
for (co in cohorts[-1]) CELLS[[co]] <- streams(ROS[[co]]$address, co)
SM <- list(); summ <- function(co, ct, cu, a, n_w, n_wa) {
  data.frame(cohort = co, cut_type = ct, cut = cu, n_wallets = n_w, wallets_active = n_wa, active_weeks = nrow(a), near = sum(a$near),
             near_share = if (nrow(a)) mean(a$near) else NA_real_, i_zero_share = if (nrow(a)) mean(a$I == 0) else NA_real_,
             i_one_share = if (nrow(a)) mean(a$I == 1) else NA_real_, median_I = if (nrow(a)) stats::median(a$I) else NA_real_,
             mean_I = if (nrow(a)) mean(a$I) else NA_real_, median_flow_usd = if (nrow(a)) stats::median(a$A1) else NA_real_,
             total_flow_usd = sum(a$A1), netin_share_of_imbalanced = if (any(a$I > 0)) mean(a$in1[a$I > 0] > a$out1[a$I > 0]) else NA_real_, stringsAsFactors = FALSE)
}
for (co in cohorts) {
  x <- CELLS[[co]]; r <- ROS[[co]]
  wt <- wallet_table(x, r$address); wt$category <- r$category; wt$in_baseline <- r$in_baseline
  write_csv_doc(wt, file.path(OUT, sprintf("weekly_wallet_%s.csv", co)), c(
    sprintf("Weekly stablecoin outcomes per address, cohort %s, Monday weeks 2020-01-06 to 2024-12-23, legs of at least $1, I recoded to 0 when R <= 1e-6 before or after the filter.", co),
    "Denominator of near-balance, I = 0, I = 1 and mean I: active weeks (n_active). Each active week counts once. Units: weeks; sum_F, in1, out1 in dollars at par."))
  dbExecute(con, "PRAGMA threads=4;")
  duckdb_register(con, "cells_df", x[, c("wallet", "week", "in0", "out0", "in1", "out1", "n1", "active", "I", "near")], overwrite = TRUE)
  dbExecute(con, sprintf("COPY (SELECT * FROM cells_df ORDER BY wallet, week) TO '%s' (FORMAT PARQUET, COMPRESSION ZSTD)", q(file.path(OUT, sprintf("cells_%s.parquet", co)))))
  dbExecute(con, sprintf("PRAGMA threads=%d;", as.integer(Sys.getenv("DUCK_THREADS", "4"))))
  a <- x[x$active, ]; a$category <- r$category[match(a$wallet, r$address)]; a$in_baseline <- r$in_baseline[match(a$wallet, r$address)]
  a$yr <- format(a$week, "%Y")
  SM[[length(SM) + 1L]] <- summ(co, "overall", "all", a, nrow(r), length(unique(a$wallet)))
  for (g in sort(unique(r$category))) SM[[length(SM) + 1L]] <- summ(co, "category", g, a[a$category == g, ], sum(r$category == g), length(unique(a$wallet[a$category == g])))
  for (y in sort(unique(a$yr))) SM[[length(SM) + 1L]] <- summ(co, "year", y, a[a$yr == y, ], nrow(r), length(unique(a$wallet[a$yr == y])))
  for (b in c(TRUE, FALSE)) if (any(r$in_baseline == b))
    SM[[length(SM) + 1L]] <- summ(co, "overlap_with_baseline", if (b) "on the baseline roster" else "not on the baseline roster", a[a$in_baseline == b, ], sum(r$in_baseline == b), length(unique(a$wallet[a$in_baseline == b])))
  say(R0, "%-14s wallets active %d | active weeks %s | near-balance %.4f | median I %.4f | I=0 %.4f | I=1 %.4f", co,
      length(unique(a$wallet)), f0(nrow(a)), mean(a$near), stats::median(a$I), mean(a$I == 0), mean(a$I == 1))
}
SMD <- do.call(rbind, SM)
write_csv_doc(SMD, file.path(OUT, "weekly_summary.csv"), c(
  "Weekly stablecoin outcomes by cohort and cut. Shares and medians over active wallet-weeks (active_weeks); legs of at least $1; I recoded as in the panel.",
  "n_wallets counts the cut's addresses on the roster, active or not. Units: shares; dollars at par. Medians carry no interval."))
flush_report(R0)
cat("ALL GATES PASSED\n")
