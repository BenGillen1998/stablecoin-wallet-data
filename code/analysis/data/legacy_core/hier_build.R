#!/usr/bin/env Rscript
# ============================================================
# hier_build.R -- TASK A, DATA CONSTRUCTION. Builds the weekly hierarchy panel
# from the adopted four-stream panel and emits a build report.
#
#   Rscript hier_build.R
#   Env: FIT_DIR, OUT_DIR_H, PRICE_CSV, ROLES_CSV, EXPECT_PANEL_MD5,
#        EPS [1e-6], FLOOR_USD [1],
#        BALANCE_CELLS_CSV + BALANCE_PANEL_FLOOR [0|1] -- REQUIRED (the balance
#        convention of 2026-09-15), or BALANCE_RULE=stream_only to rebuild a
#        pre-2026-09-15 panel on purpose,
#        TARGETS_CSV -- this panel's p5_build_targets.csv (task P5); see
#        hier_targets.R for what happens without it
#
# ---------------------------------------------------------------------------
# WHAT THIS PRODUCES. One row per wallet-episode-week with the whole decision
# chain (Z, B, C, H_E, H_S, A_E, A_S, I_S, M_S, D_S) plus the inherited
# covariates and the frozen bases' inputs, saved as hier_panel.rds for the fit
# scripts. Nothing is fit here.
#
# THE FOUR DESCRIPTIVE REPRODUCTIONS ARE THE POINT. The spec is explicit that
# if 8.6% / 41,086 / 0.019 / 70.6% do not come back, the construction is wrong.
# They are computed from the constructed columns, not carried over, so they are
# a real check on the re-expression rather than a restatement of it.
# THOSE FOUR NUMBERS BELONG TO THE ADOPTED ROSTER (2026-09-17). Any other panel is
# held to its own targets, which task P5 computes from the raw streams and this
# script reads from TARGETS_CSV; hier_targets.R decides which set applies.
#
# TWO CONVENTIONS AWAIT BEN'S CONFIRMATION (the spec says "BEN TO CONFIRM
# BOTH"), so both are parameterised and BOTH are reported:
#   eps       = 1e-6  numerical floor separating a balanced week from a
#                     directional one. NOT a materiality threshold.
#   FLOOR_USD = 1     the KPI suite's $1 leg floor, applied to A/I.
# The report prints the descriptive targets under BOTH floor settings, so the
# choice can be made on evidence instead of being baked in here.
#
# THE FLOOR IS OFF WHEN THE COUNT GATES RUN. The paper's 41,086 and the
# tab:streams n+ counts are RAW positive-cell counts. Applying a $1 floor first
# drops sub-dollar legs, moves H, and the gate fails for a reason that has
# nothing to do with the construction. So the gates run on floor_usd = 0 and
# the floored figures are reported beside them.
#
# ROUND-TRIP IS CHECKED RELATIVELY. A_E reaches ~1e9 on this panel; double
# precision carries ~1e-7 of absolute error there, so an absolute 1e-9 gate is
# unsatisfiable on a correct construction. Both figures are printed.
# ============================================================

suppressMessages({ library(splines) })
`%||%` <- function(a, b) {
  if (is.null(a)) return(b)
  if (is.character(a) && length(a) == 1L && (is.na(a) || !nzchar(a))) return(b)
  a
}
FIT_DIR <- Sys.getenv("FIT_DIR") %||% stop("set FIT_DIR to the adopted fit directory")
OUT <- Sys.getenv("OUT_DIR_H") %||%
         file.path(dirname(normalizePath(FIT_DIR, winslash = "/", mustWork = FALSE)), "hierarchy")
PRICE <- Sys.getenv("PRICE_CSV") %||% "eth_price_weekly.csv"
ROLES <- Sys.getenv("ROLES_CSV") %||% "wallet_roles.csv"
EPS   <- as.numeric(Sys.getenv("EPS") %||% "1e-6")
FLOOR <- as.numeric(Sys.getenv("FLOOR_USD") %||% "1")
# THE BALANCE CONVENTION HAS NO DEFAULT (2026-09-15). Which weeks are balanced
# decides which weeks have a direction at all, so a build that picked one
# silently would decide A4's population silently.
BAL_CSV   <- Sys.getenv("BALANCE_CELLS_CSV")
BAL_FLOOR <- Sys.getenv("BALANCE_PANEL_FLOOR")
BAL_RULE  <- Sys.getenv("BALANCE_RULE") %||% (if (nzchar(BAL_CSV)) "either" else "")
if (!BAL_RULE %in% c("either", "stream_only"))
  stop("no balance convention. Set BALANCE_CELLS_CSV (this roster's p3_cell_aggregates.csv) and ",
       "BALANCE_PANEL_FLOOR (0 or 1: the floor of this panel's own streams) for the 2026-09-15 ",
       "rule, or BALANCE_RULE=stream_only to rebuild a pre-2026-09-15 panel on purpose")
if (BAL_RULE == "either") {
  if (!nzchar(BAL_CSV) || !file.exists(BAL_CSV)) stop("BALANCE_CELLS_CSV not found: '", BAL_CSV, "'")
  if (!BAL_FLOOR %in% c("0", "1"))
    stop("BALANCE_PANEL_FLOOR must be 0 or 1 -- which P3 floor this panel's own streams carry")
}
if (identical(normalizePath(OUT, winslash = "/", mustWork = FALSE),
              normalizePath(FIT_DIR, winslash = "/", mustWork = FALSE)))
  stop("OUT_DIR_H resolves to the adopted fit directory. Refusing to write into it.")
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
for (f in c("hier_lib.R", "hier_targets.R"))
  if (!file.exists(f)) stop("missing ", f, " beside this script")
source("hier_lib.R"); source("hier_targets.R")

L <- character(0); viol <- character(0)
add  <- function(fmt, ...) { l <- sprintf(fmt, ...); cat(l, "\n"); L <<- c(L, l) }
flag <- function(fmt, ...) { m <- sprintf(fmt, ...); viol <<- c(viol, m); add("  ** %s", m) }

add("hier_build.R (task A, construction) run on %s", format(Sys.time()))
add("fit dir : %s", FIT_DIR)
add("out     : %s", OUT)
for (s in c("hier_build.R", "hier_lib.R", "hier_targets.R"))
  if (file.exists(s)) add("script  : %-16s md5 %s", s, tools::md5sum(s))
add("slurm   : job %s", Sys.getenv("SLURM_JOB_ID", "n/a"))
add("eps     : %.3g   (numerical floor for D_S; PRE-SPECIFIED, awaiting confirmation)", EPS)
add("$1 floor: %.2f    (applied to A/I; awaiting confirmation -- both reported below)", FLOOR)
add("balance : %s", if (BAL_RULE == "either")
      sprintf("M <= eps at $0 OR $1 (2026-09-15) | panel streams at $%s | cells %s", BAL_FLOOR, BAL_CSV) else
      "stream_only -- the pre-2026-09-15 build, requested explicitly")

# ---- panel + md5 -----------------------------------------------------------
panel_f <- file.path(FIT_DIR, "joint_model_data.rds")
want <- Sys.getenv("EXPECT_PANEL_MD5", unset = NA_character_)
add(""); add("=== provenance ===")
if (!file.exists(panel_f)) stop("no panel at ", panel_f)
got <- unname(tools::md5sum(panel_f))
add("  panel md5 %s%s", got,
    if (!is.na(want) && nzchar(want))
      sprintf(" | EXPECT %s -> %s", want, if (identical(got, want)) "MATCH" else "** MISMATCH **")
    else " | EXPECT unset")
if (!is.na(want) && nzchar(want) && !identical(got, want))
  stop("panel md5 mismatch. Refusing: row counts and file size do NOT distinguish these panels.")
md <- readRDS(panel_f)
md$week <- as.Date(md$week)
add("  rows %d | episodes %d | wallet-weeks %d", nrow(md),
    length(unique(as.character(md$wallet))), nrow(md) / 4L)

# ---- price join gate -------------------------------------------------------
add(""); add("=== price join gate ===")
if (!file.exists(PRICE)) stop("missing ", PRICE)
pr <- utils::read.csv(PRICE, stringsAsFactors = FALSE, comment.char = "#")
pcol <- intersect(c("vwap_usd", "price", "eth_usd", "vwap"), names(pr))[1]
wcol <- intersect(c("week", "date", "week_start"), names(pr))[1]
pr <- data.frame(week = as.Date(pr[[wcol]]), price = as.numeric(pr[[pcol]]))
pr <- pr[is.finite(pr$price) & pr$price > 0, ]
wk <- sort(unique(md$week)); miss <- setdiff(as.character(wk), as.character(pr$week))
add("  panel weeks %d | matched %d | unmatched %d", length(wk), length(wk) - length(miss), length(miss))
if (length(miss)) stop(sprintf("%d panel week(s) have no price -- an unmatched week would silently zero that week's Ether volume", length(miss)))
add("  GATE PASSED -- %d/%d (260/260 expected)", length(wk) - length(miss), length(wk))
if (length(wk) != 260L) flag("panel has %d distinct weeks, expected 260", length(wk))

# ---- wide by (episode, week) ----------------------------------------------
RESP <- c("eth_bought", "eth_sold", "sc_bought", "sc_sold")
long <- data.frame(id = as.character(md$wallet), week = md$week,
                   response = as.character(md$response), y = as.numeric(md$y),
                   stringsAsFactors = FALSE)
sub1 <- function(r) { s <- long[long$response == r, c("id", "week", "y")]; names(s)[3] <- r; s }
W <- Reduce(function(a, b) merge(a, b, by = c("id", "week")), lapply(RESP, sub1))
stopifnot(nrow(W) * 4L == nrow(md))
# COVARIATES ARE CELL-LEVEL: t_num, tenure, ETHPRICE_z and T6MFF_z are
# properties of a wallet-week, repeated across its four response rows. Taking
# them with unique() over all four rows LOOKS equivalent and is not: if the
# values ever differ across responses -- even by floating-point noise -- unique()
# returns four rows per cell, the merge multiplies the panel fourfold, and the
# only symptom is a bare stopifnot several lines later. So take them from ONE
# response and ASSERT constancy, which names the problem if it ever occurs.
cvars <- c(t_num = "t_num", tenure = "weeks_since_start",
           ETHPRICE_z = "ETHPRICE", T6MFF_z = "T6MFF")
ref_resp <- RESP[1]
key_all <- paste(as.character(md$wallet), format(md$week), sep = "|")
for (nm in names(cvars)) {
  v <- md[[cvars[[nm]]]]
  if (is.null(v)) stop("the panel has no column '", cvars[[nm]], "'")
  rng <- tapply(as.numeric(v), key_all, function(x) diff(range(x)))
  wrst <- max(rng, na.rm = TRUE)
  if (is.finite(wrst) && wrst > 1e-9)
    stop(sprintf(paste0("covariate '%s' is NOT constant within a wallet-week ",
      "(max within-cell range %.6g). It is treated as cell-level here; if it is ",
      "genuinely response-specific the hierarchy needs a different construction."),
      cvars[[nm]], wrst))
}
sel <- md$response == ref_resp
cov1 <- data.frame(id = as.character(md$wallet)[sel], week = md$week[sel],
                   t_num = md$t_num[sel], tenure = md$weeks_since_start[sel],
                   ETHPRICE_z = md$ETHPRICE[sel], T6MFF_z = md$T6MFF[sel],
                   stringsAsFactors = FALSE)
if (anyDuplicated(paste(cov1$id, format(cov1$week))))
  stop("the panel has duplicate (episode, week) rows within response '", ref_resp, "'")
W <- merge(W, cov1, by = c("id", "week"))
stopifnot(nrow(W) * 4L == nrow(md))
W$price <- pr$price[match(W$week, pr$week)]
W$base <- sub("_ep[0-9]+$", "", W$id)

# colClasses='character': read.csv otherwise parses 0x... addresses as numerics
if (file.exists(ROLES)) {
  rl <- utils::read.csv(ROLES, stringsAsFactors = FALSE, colClasses = "character")
  W$role <- rl$memo_group[match(W$base, tolower(rl$wallet))]
  nna <- sum(is.na(W$role)); W$role[is.na(W$role)] <- "Unidentified"
  add("  role labels joined (%d fell back to Unidentified)", nna)
} else { W$role <- "Unidentified"; flag("no roles CSV at %s -- every cell labelled Unidentified", ROLES) }
# Unidentified is the REFERENCE level, per tab:roles
W$role <- relevel(factor(W$role), ref = "Unidentified")

# ---- the hierarchy, both floor settings ------------------------------------
H0 <- make_hierarchy(W$eth_bought, W$eth_sold, W$sc_bought, W$sc_sold, W$price,
                     eps = EPS, floor_usd = 0)
HF <- make_hierarchy(W$eth_bought, W$eth_sold, W$sc_bought, W$sc_sold, W$price,
                     eps = EPS, floor_usd = FLOOR)

# ---- the descriptive reproductions (gates run on floor_usd = 0) ------------
# WHICH TARGETS: hier_targets.R (2026-09-17) -- this panel's P5 targets through
# TARGETS_CSV, the published values on the adopted panel, and otherwise none, which
# is flagged. The gated quantities are computed here from the constructed columns
# and P5 computes its own from the raw streams, so a match is a real check.
add(""); add("=== descriptive reproductions (the construction check) ===")
TG <- resolve_build_targets(got)
add("  targets : %s", TG$source)
n_cell <- nrow(W)
z0 <- sum(H0$Z == 0L); z0p <- 100 * z0 / n_cell
nHS <- sum(H0$H_S == 1L)
nHE <- sum(H0$H_E == 1L)
mS <- H0$M_S[H0$H_S == 1L]
med <- median(mS, na.rm = TRUE); shr <- mean(mS < 0.1, na.rm = TRUE)
GOT <- c(cells = n_cell, Z0_count = z0, Z0_share = z0 / n_cell, H_S_count = nHS,
         median_M_S = med, share_M_S_lt_0.1 = shr)
GATE <- build_target_gates(GOT, TG)
LAB <- c(cells = "wallet-weeks", Z0_count = "Z == 0 (four-stream inactive)",
         Z0_share = "inactive share", H_S_count = "H_S == 1 (SC-active weeks)",
         median_M_S = "median M_S", share_M_S_lt_0.1 = "share M_S < 0.1")
shown <- function(x, k) if (!is.finite(x)) "--" else
  if (k %in% c("cells", "Z0_count", "H_S_count")) format(x, big.mark = ",", scientific = FALSE) else sprintf("%.10f", x)
add("  %-30s %16s %16s %10s", "", "this build", "target", "tolerance")
for (k in TARGET_METRICS) {
  gi <- if (is.null(GATE)) GATE else GATE[GATE$metric == k, , drop = FALSE]
  tv <- if (is.null(TG$v)) NA_real_ else TG$v[[k]]
  st <- if (is.null(gi)) "no target" else if (!nrow(gi)) "not gated" else if (gi$pass) "ok" else "** DIFFERS"
  add("  %-30s %16s %16s %10s  %s", LAB[[k]], shown(GOT[[k]], k), shown(tv, k),
      if (!is.null(gi) && nrow(gi)) format(gi$tol) else "", st)
}
add("  %-30s %16s %16s", "H_E == 1 (ETH-active weeks)", format(nHE, big.mark = ","), "(no target)")
if (is.null(GATE)) {
  flag("no descriptive targets for this panel (md5 %s): the construction check did NOT run. Pass TARGETS_CSV=<this panel's p5_build_targets.csv> from task P5", got)
} else for (i in which(!GATE$pass)) {
  k <- GATE$metric[i]
  flag("%s = %s differs from its target %s (tolerance %s; %s targets) -- the construction does not reproduce the panel's descriptives",
       LAB[[k]], shown(GATE$got[i], k), shown(GATE$target[i], k), format(GATE$tol[i]), TG$kind)
}
mE <- H0$M_E[H0$H_E == 1L]
add("  (descriptive only, no fit) median M_E %.4f | share < 0.1 %.1f%%",
    median(mE, na.rm = TRUE), 100 * mean(mE < 0.1, na.rm = TRUE))

# ---- the round-trip --------------------------------------------------------
add(""); add("=== reparameterization round-trip ===")
rE <- roundtrip_maxdev(H0$A_E, H0$I_E, H0$eth_in_usd, H0$eth_out_usd)
rS <- roundtrip_maxdev(H0$A_S, H0$I_S, H0$sc_in_usd,  H0$sc_out_usd)
add("  Ether      abs %.3g | rel %.3g  (over %d cells)", rE$abs, rE$rel, rE$n)
add("  Stablecoin abs %.3g | rel %.3g  (over %d cells)", rS$abs, rS$rel, rS$n)
add("  Gate is RELATIVE: A_E reaches %.3g, where double precision carries ~%.1g",
    max(H0$A_E, na.rm = TRUE), max(H0$A_E, na.rm = TRUE) * 2.22e-16)
add("  of absolute error -- an absolute 1e-9 gate is unsatisfiable on a correct build.")
if (!is.finite(rS$rel) || rS$rel > 1e-9) flag("stablecoin round-trip fails at 1e-9 RELATIVE (%.3g)", rS$rel)
if (!is.finite(rE$rel) || rE$rel > 1e-9) flag("Ether round-trip fails at 1e-9 RELATIVE (%.3g)", rE$rel)

# ---- eps and the floor: what each convention costs --------------------------
add(""); add("=== the two conventions awaiting confirmation ===")
add("  eps = %.3g", EPS)
add("    active SC cells with M_S == 0 EXACTLY : %6d (%.2f%%)",
    sum(mS == 0, na.rm = TRUE), 100 * mean(mS == 0, na.rm = TRUE))
add("    active SC cells with M_S < 1e-3       : %6d (%.2f%%)",
    sum(mS < 1e-3, na.rm = TRUE), 100 * mean(mS < 1e-3, na.rm = TRUE))
add("    these cells get NO direction (D_S is NA), which is the balanced-week")
add("    convention the paper needs to state.")
mSF <- HF$M_S[HF$H_S == 1L]
add("  $1 leg floor = %.2f", FLOOR)
add("    %-28s floor OFF %10s | floor ON %10s", "", "", "")
add("    %-28s %10d | %10d", "H_S cells", nHS, sum(HF$H_S == 1L))
add("    %-28s %10d | %10d", "Z == 0 cells", z0, sum(HF$Z == 0L))
add("    %-28s %10.4f | %10.4f", "median M_S", med, median(mSF, na.rm = TRUE))
add("    %-28s %10.4f | %10.4f", "share M_S < 0.1", shr, mean(mSF < 0.1, na.rm = TRUE))
add("    The gates above run with the floor OFF, because their targets (41,086 and")
add("    the tab:streams counts; P5's for a new roster) are RAW positive-cell counts")
add("    of the panel's own streams.")

USE <- if (FLOOR > 0) HF else H0

# ---- the balance convention (Ben, 2026-09-15) --------------------------------
# A stablecoin week is BALANCED iff M <= EPS on EITHER the unfloored ($0) or the
# floored ($1) streams. Balanced weeks take A3's point mass at zero and have no
# direction, so A4 never sees them; every other week keeps this panel's own M and
# D. Why: the $1 floor drops the sub-dollar outflow pieces of exact pass-throughs
# and manufactures a micro-imbalance that the 1e-6 gate then admits -- 1,276
# weeks on the final roster, 98.6% read as net inflow
# (p3_direction_items_report.txt). The floor itself stands.
#
# M at $0 and at $1 comes from the P3 cell pass (p3_cell_aggregates.csv), joined
# on (address, week). This panel's own M is tested as well, so a week the panel
# balances stays balanced whatever the P3 pass says at the margin.
#
# IT ALSO MOVES WEEKS THE FLOOR NEVER TOUCHED. Until now A3's zero class was
# M_S == 0 EXACTLY while A4 already dropped M_S <= EPS, so a week balanced to
# float precision (0 < M_S <= 1e-6) sat in A3's continuous part near logit -30
# and had no direction in A4. Those weeks are balanced under the rule too; the
# report counts them apart from the floor-manufactured ones.
#
# I_S IS KEPT RAW, so the round-trip still checks the construction, and the raw
# M is kept as M_S_raw. Only the modelled M_S and D_S follow the rule.
USE$M_S_raw <- USE$M_S
hs <- USE$H_S == 1L
bal_stream <- hs & !is.na(USE$M_S) & USE$M_S <= EPS
BAL_MD5 <- NA_character_
if (BAL_RULE == "stream_only") {
  USE$balanced_S <- as.integer(bal_stream)
  add(""); add("=== balance convention: stream_only (the pre-2026-09-15 build, requested explicitly) ===")
  add("  A3's zero class is M_S == 0 exactly while A4 drops M_S <= eps; the two differ on %d week(s).",
      sum(bal_stream & USE$M_S > 0))
} else {
  suppressMessages({ library(DBI); library(duckdb) })
  src <- gsub("'", "''", BAL_CSV)
  con <- dbConnect(duckdb())
  have <- dbGetQuery(con, sprintf("DESCRIBE SELECT * FROM read_csv_auto('%s')", src))$column_name
  need <- c("address", "week", "stream", "v_ge_0", "v_ge_1")
  if (length(setdiff(need, have))) {
    dbDisconnect(con, shutdown = TRUE)
    stop(basename(BAL_CSV), " lacks column(s) ", paste(setdiff(need, have), collapse = ", "),
         " -- the balance test needs a p3_cell_aggregates.csv built with floors 0 and 1")
  }
  bc <- dbGetQuery(con, sprintf(paste(
    "SELECT lower(CAST(address AS VARCHAR)) AS address, CAST(week AS DATE) AS week,",
    "  SUM(CASE WHEN stream = 'sc_in'  THEN CAST(v_ge_0 AS DOUBLE) ELSE 0 END) AS in0,",
    "  SUM(CASE WHEN stream = 'sc_out' THEN CAST(v_ge_0 AS DOUBLE) ELSE 0 END) AS out0,",
    "  SUM(CASE WHEN stream = 'sc_in'  THEN CAST(v_ge_1 AS DOUBLE) ELSE 0 END) AS in1,",
    "  SUM(CASE WHEN stream = 'sc_out' THEN CAST(v_ge_1 AS DOUBLE) ELSE 0 END) AS out1",
    "FROM read_csv_auto('%s', types = {'address': 'VARCHAR'})",
    "WHERE stream IN ('sc_in', 'sc_out') GROUP BY 1, 2"), src))
  dbDisconnect(con, shutdown = TRUE)
  BAL_MD5 <- unname(tools::md5sum(BAL_CSV))
  bc$A0 <- bc$in0 + bc$out0; bc$A1 <- bc$in1 + bc$out1
  bc$M0 <- ifelse(bc$A0 > 0, abs(bc$in0 - bc$out0) / bc$A0, NA_real_)
  bc$M1 <- ifelse(bc$A1 > 0, abs(bc$in1 - bc$out1) / bc$A1, NA_real_)
  kb <- paste(bc$address, format(bc$week))
  if (anyDuplicated(kb)) stop("the P3 cells are not unique on (address, week) after aggregation")
  kp <- paste(tolower(W$base), format(W$week))
  j <- match(kp, kb)
  A0 <- bc$A0[j]; A1 <- bc$A1[j]; M0 <- bc$M0[j]; M1 <- bc$M1[j]

  add(""); add("=== balance convention (2026-09-15): balanced iff M <= %g at $0 OR at $1 ===", EPS)
  add("  P3 cells : %s", BAL_CSV)
  add("             md5 %s | %d address-weeks with stablecoin volume at $0 | %d at $1",
      BAL_MD5, sum(bc$A0 > 0), sum(bc$A1 > 0))
  grew <- sum(bc$A1 > bc$A0 + pmax(1e-9 * bc$A0, 1e-9))
  if (grew) flag("%d P3 address-week(s) carry MORE stablecoin volume at $1 than at $0 -- a floor only removes", grew)

  # every stablecoin-active week of the panel must be found, or the rule silently skips it
  nomatch <- hs & (is.na(A0) | !(A0 > 0))
  add("  stablecoin-active panel weeks : %d | with P3 volume at $0 : %d", sum(hs), sum(hs & !nomatch))
  if (any(nomatch))
    stop(sprintf(paste0("%d stablecoin-active panel week(s) have no stablecoin volume in %s at $0 ",
                        "(first: %s). The two passes disagree on which weeks are active, so the ",
                        "balance test cannot be applied -- is it this roster's cell table?"),
                 sum(nomatch), basename(BAL_CSV), paste(head(kp[nomatch], 3), collapse = "; ")))

  # the P3 pass against this panel, at the panel's own floor
  Af <- if (BAL_FLOOR == "1") A1 else A0
  Mf <- if (BAL_FLOOR == "1") M1 else M0
  actf <- !is.na(Af) & Af > 0
  gap <- abs(USE$A_S - Af)
  bal_p3f <- hs & actf & !is.na(Mf) & Mf <= EPS
  xc <- c(active_panel_only = sum(hs & !actf), active_p3_only = sum(!hs & actf),
          volume_over_tol = sum(hs & actf & gap > pmax(1e-6 * Af, 1e-6)),
          balanced_panel_only = sum(bal_stream & !bal_p3f), balanced_p3_only = sum(bal_p3f & !bal_stream))
  add("  cross-check against the P3 pass at this panel's own floor ($%s), panel weeks only:", BAL_FLOOR)
  add("    active here, not in P3 : %d | active in P3, not here : %d",
      xc[["active_panel_only"]], xc[["active_p3_only"]])
  add("    volume differs beyond rel 1e-6 / abs 1e-6 : %d (max relative gap %.3g)", xc[["volume_over_tol"]],
      if (any(hs & actf)) max((gap / Af)[hs & actf]) else NA_real_)
  add("    balanced by this panel's M only : %d | by P3's M only : %d",
      xc[["balanced_panel_only"]], xc[["balanced_p3_only"]])
  if (xc[["active_panel_only"]] + xc[["active_p3_only"]] > 0)
    flag("the panel and the P3 pass disagree on stablecoin activity at $%s in %d week(s)", BAL_FLOOR,
         xc[["active_panel_only"]] + xc[["active_p3_only"]])
  if (xc[["volume_over_tol"]] > 0)
    flag("stablecoin volume differs from the P3 pass beyond tolerance in %d week(s)", xc[["volume_over_tol"]])

  b0 <- hs & !is.na(M0) & M0 <= EPS
  b1 <- hs & !is.na(A1) & A1 > 0 & !is.na(M1) & M1 <= EPS
  bal <- bal_stream | b0 | b1
  mraw <- USE$M_S_raw; draw <- USE$D_S
  zero0 <- hs & !is.na(mraw) & mraw == 0
  tiny  <- bal & !is.na(mraw) & mraw > 0 & mraw <= EPS
  big   <- bal & !is.na(mraw) & mraw > EPS
  by0   <- big & b0
  by1   <- big & !b0 & b1
  d_in  <- sum(big & draw %in% 1L); d_out <- sum(big & draw %in% 0L)
  a4_before <- sum(!is.na(draw))

  # the dust check: P3 weeks with a direction at $0 but none at $1
  pb <- bc$address %in% unique(tolower(W$base))
  e0n1 <- pb & !is.na(bc$M0) & bc$M0 > EPS & !(bc$A1 > 0 & !is.na(bc$M1) & bc$M1 > EPS)
  e0n1_novol <- e0n1 & !(bc$A1 > 0)
  in_a4 <- kb %in% kp[!is.na(draw) & !big]

  m_old <- mraw[hs]; m_new <- ifelse(bal, 0, mraw)[hs]
  d_old <- draw[!is.na(draw)]; d_new <- draw[!is.na(draw) & !big]
  add("  balanced weeks -- A3's zero mass : %d of %d (%.2f%%); A3's zero class before, M_S == 0 exactly: %d (%.2f%%)",
      sum(bal), sum(hs), 100 * mean(bal[hs]), sum(zero0), 100 * mean(zero0[hs]))
  add("  moved INTO the zero mass : %d", sum(tiny) + sum(big))
  add("    0 < M_S <= eps here (float-precision balance; A3 continuous before, never in A4) : %d", sum(tiny))
  add("    M_S > eps here, but M <= eps at $0                                            : %d", sum(by0))
  add("    M_S > eps here and at $0, but M <= eps at $1                                  : %d", sum(by1))
  add("    of the moved weeks with M_S > eps, M_S == 1 (one-sided)                       : %d", sum(big & mraw == 1))
  add("  moved OUT of A4 : %d (net inflow %d | net outflow %d; inflow share %.3f)",
      sum(big), d_in, d_out, d_in / max(d_in + d_out, 1))
  add("  A4 weeks : %d -> %d", a4_before, a4_before - sum(big))
  add("  dust check -- P3 weeks direction-eligible at $0 but not at $1 (this panel's addresses) : %d", sum(e0n1))
  add("    no stablecoin volume at $1 : %d | in A4 after the rule : %d", sum(e0n1_novol), sum(e0n1_novol & in_a4))
  add("    balanced at $1             : %d | in A4 after the rule : %d",
      sum(e0n1 & !e0n1_novol), sum(e0n1 & !e0n1_novol & in_a4))
  if (BAL_FLOOR == "1" && any(e0n1 & in_a4))
    flag("%d week(s) with no direction at $1 are in A4 on a $1 panel", sum(e0n1 & in_a4))
  if (BAL_FLOOR == "0")
    add("    On a $0 panel a week with no volume at $1 keeps its $0 direction: there is no floored stream to test.")
  add("  descriptive before -> after : zero share %.4f -> %.4f | median M_S %.4f -> %.4f | share M_S < 0.1 %.4f -> %.4f | Pr(D_S = 1) %.4f -> %.4f",
      mean(m_old == 0), mean(m_new == 0), median(m_old), median(m_new),
      mean(m_old < 0.1), mean(m_new < 0.1), mean(d_old == 1L), mean(d_new == 1L))

  counts <- c(panel_floor = as.numeric(BAL_FLOOR), stablecoin_active = sum(hs), zero_before = sum(zero0),
    balanced = sum(bal), balanced_stream = sum(bal_stream), moved_from_float = sum(tiny),
    moved_from_gt_eps = sum(big), moved_by_0_test = sum(by0), moved_by_1_test_only = sum(by1),
    moved_eq_1 = sum(big & mraw == 1), a4_before = a4_before, a4_after = a4_before - sum(big),
    a4_moved_out = sum(big), a4_moved_out_inflow = d_in, a4_moved_out_outflow = d_out,
    dust_e0_not_1 = sum(e0n1), dust_no_volume_at_1 = sum(e0n1_novol),
    dust_no_volume_in_a4_after = sum(e0n1_novol & in_a4), dust_balanced_at_1 = sum(e0n1 & !e0n1_novol),
    dust_balanced_in_a4_after = sum(e0n1 & !e0n1_novol & in_a4), dust_in_a4_after = sum(e0n1 & in_a4),
    xcheck_active_panel_only = xc[["active_panel_only"]], xcheck_active_p3_only = xc[["active_p3_only"]],
    xcheck_volume_over_tol = xc[["volume_over_tol"]],
    xcheck_balanced_panel_only = xc[["balanced_panel_only"]], xcheck_balanced_p3_only = xc[["balanced_p3_only"]],
    zero_share_before = mean(m_old == 0), zero_share_after = mean(m_new == 0),
    median_M_before = median(m_old), median_M_after = median(m_new),
    share_lt01_before = mean(m_old < 0.1), share_lt01_after = mean(m_new < 0.1),
    prD_before = mean(d_old == 1L), prD_after = mean(d_new == 1L))
  write.csv(data.frame(metric = names(counts), value = unname(counts)),
            file.path(OUT, "hier_balance_counts.csv"), row.names = FALSE)
  chg <- bal & !is.na(mraw) & mraw > 0
  write.csv(data.frame(id = W$id, address = tolower(W$base), week = format(W$week), t_num = W$t_num,
                       A_S = USE$A_S, M_S_panel = mraw, D_S_panel = draw,
                       A_0 = A0, M_0 = M0, A_1 = A1, M_1 = M1,
                       reason = ifelse(tiny, "float_balanced", ifelse(by0, "balanced_at_0", "balanced_at_1")),
                       stringsAsFactors = FALSE)[chg, , drop = FALSE],
            file.path(OUT, "hier_balance_changed_cells.csv"), row.names = FALSE)
  add("  wrote hier_balance_counts.csv, hier_balance_changed_cells.csv (%d changed weeks)", sum(chg))

  USE$M_S[bal] <- 0
  USE$D_S[bal] <- NA_integer_
  USE$balanced_S <- as.integer(bal)
}

# ---- assemble and save -----------------------------------------------------
P <- cbind(W[, c("id", "base", "week", "t_num", "tenure", "ETHPRICE_z", "T6MFF_z", "price", "role")],
           USE)
P$wallet_episode <- factor(P$id)
attr(P, "eps") <- EPS; attr(P, "floor_usd") <- FLOOR
attr(P, "panel_md5") <- got
attr(P, "balance_rule") <- if (BAL_RULE == "either")
  sprintf("either: M <= %g at $0 or $1 (2026-09-15); panel streams at $%s; P3 cells md5 %s", EPS, BAL_FLOOR, BAL_MD5) else
  "stream_only: the pre-2026-09-15 build (A3 zero class = M_S == 0 exactly)"
attr(P, "balance_cells_md5") <- BAL_MD5
saveRDS(P, file.path(OUT, "hier_panel.rds"))
add(""); add("=== emitted ===")
add("  hier_panel.rds  %d wallet-weeks | floor_usd = %.2f applied to A/I", nrow(P), FLOOR)
add("  Z==1 %d | B==1 %d | C defined on %d | H_S %d | H_E %d",
    sum(P$Z == 1L), sum(P$B == 1L, na.rm = TRUE), sum(!is.na(P$C)),
    sum(P$H_S == 1L), sum(P$H_E == 1L))
add("  A3 zero mass (H_S == 1 & M_S == 0) %d | A4 weeks (D_S defined) %d | balance rule: %s",
    sum(P$H_S == 1L & P$M_S == 0, na.rm = TRUE), sum(!is.na(P$D_S)), BAL_RULE)

id <- hier_identities(P)
add(""); add("=== model-free participation identities (the fits must reproduce these) ===")
add("  p %.4f | rho %.4f | omega %.4f | q_S %.4f | q_E %.4f",
    id$p, id$rho, id$omega, id$q_S, id$q_E)
if (abs(id$q_S - id$q_S_direct) > 1e-10)
  flag("q_S identity does not equal Pr(H_S=1|Z=1): %.6f vs %.6f", id$q_S, id$q_S_direct)
write.csv(data.frame(quantity = c("p","rho","omega","q_S","q_E","n","n_active"),
                     value = c(id$p, id$rho, id$omega, id$q_S, id$q_E, id$n, id$n_active)),
          file.path(OUT, "hier_identities.csv"), row.names = FALSE)

DESC <- data.frame(
  metric = c("cells", "Z0_share", "H_S", "H_E", "median_M_S", "share_M_S_lt_0.1",
             "median_M_E", "share_M_E_lt_0.1", "M_S_eq_0", "M_S_lt_1e-3"),
  value = c(n_cell, z0p / 100, nHS, nHE, med, shr,
            median(mE, na.rm = TRUE), mean(mE < 0.1, na.rm = TRUE),
            mean(mS == 0, na.rm = TRUE), mean(mS < 1e-3, na.rm = TRUE)),
  target = if (is.null(TG$v)) rep(NA_real_, 10L) else
    unname(c(TG$v[["cells"]], TG$v[["Z0_share"]], TG$v[["H_S_count"]], NA, TG$v[["median_M_S"]],
             TG$v[["share_M_S_lt_0.1"]], NA, NA, NA, NA)),
  stringsAsFactors = FALSE)
write.csv(DESC, file.path(OUT, "hier_build_descriptives.csv"), row.names = FALSE)

add("")
if (length(viol)) {
  add("=== %d VIOLATION(S) -- reported, not suppressed ===", length(viol))
  for (v in viol) add("  * %s", v)
} else add("=== no violations: the construction reproduces every descriptive target ===")
add("")
add("Labels: inflow / outflow, never purchase / sale, in anything the paper reads.")
add("Driver identifiers (eth_bought, sc_sold, ...) are UNCHANGED in the CSVs.")
writeLines(L, file.path(OUT, "hier_build_report.txt"))
cat("\nwrote hier_panel.rds, hier_identities.csv, hier_build_descriptives.csv,\n")
cat("      hier_build_report.txt to", OUT, "\n")
