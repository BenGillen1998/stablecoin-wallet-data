#!/usr/bin/env Rscript
# ============================================================
# hier_boot_merge.R -- TASK B, MERGE PHASE. Collects the replicate files, builds
# sup-t bands per curve and jointly over the stablecoin curves, and emits the
# intervals, the MC errors and the random-effect spread ratios.
#
#   Rscript hier_boot_merge.R
#   Env: HIER_PANEL, HIER_FITS, BOOT_OUT, OUT_DIR_A, BOOT_B [500],
#        N_WEEKS [260], ALPHA [0.05], MC_R [2000], ALLOW_SHORT [0]
#
# ---------------------------------------------------------------------------
# IT REFUSES A SHORT ENSEMBLE. A merge over 380 of 500 replicates produces
# perfectly well-formed bands that are narrower than earned, and nothing
# downstream says so. Set ALLOW_SHORT=1 only to inspect a partial run, and the
# report then says on every page that the bands are not final.
#
# n_ok, NOT B, and the three failure modes are reported separately: an
# internally inconsistent simulated panel, a refit that errored, and a refit
# that converged somewhere the house bar rejects. Lumping them would hide
# whether the model or the machinery is the problem.
#
# THE JOINT BAND IS OVER THE FIVE STABLECOIN CURVES the spec names -- q_S,
# E[A_S], Pr(M_S<0.1), median M_S, Pr(D_S=1) -- standardised per point before
# the max is taken, so curves on wildly different scales (a probability and a
# dollar amount) contribute comparably. Per-curve bands are emitted too.
#
# RANDOM-EFFECT SPREADS GET A REPLICATE-MEAN/FIT RATIO. Every spread's ratio is
# reported and any ratio outside [0.95, 1.05] is FLAGGED.
#
# BOOTSTRAP DECISION 1 (Ben, 2026-09-16) retired the old "read the BASIC interval
# for a displaced spread" rule along with the parametric scheme it was written
# for: under wallet resampling a displaced spread means the ensemble is wrong,
# not that a different interval formula rescues it. The bas_lo/bas_hi columns
# stay in hier_boot_spreads.csv as reference numbers, but nothing directs the
# reader to them and the percentile interval is the interval.
# ============================================================

suppressMessages({ library(glmmTMB); library(splines) })
`%||%` <- function(a, b) {
  if (is.null(a)) return(b)
  if (is.character(a) && length(a) == 1L && (is.na(a) || !nzchar(a))) return(b)
  a
}
for (f in c("hier_lib.R", "hier_fit_lib.R", "hier_boot_lib.R"))
  if (!file.exists(f)) stop("missing ", f, " beside this script")
source("hier_lib.R"); source("hier_fit_lib.R"); source("hier_boot_lib.R")

PANEL <- Sys.getenv("HIER_PANEL") %||% "hier_panel.rds"
FITSF <- Sys.getenv("HIER_FITS")  %||% "hier_fits.rds"
OUTB  <- Sys.getenv("BOOT_OUT")   %||% "bootstrap"
OUT   <- Sys.getenv("OUT_DIR_A")  %||% dirname(normalizePath(FITSF, mustWork = FALSE))
B     <- as.integer(Sys.getenv("BOOT_B") %||% "500")
NW    <- as.integer(Sys.getenv("N_WEEKS") %||% "260")
ALPHA <- as.numeric(Sys.getenv("ALPHA") %||% "0.05")
MC_R  <- as.integer(Sys.getenv("MC_R") %||% "2000")
# the Monte Carlo error of each band factor is SEEDED (2026-09-16); see sup_t
MC_SEED <- as.integer(Sys.getenv("MC_SEED") %||% "20260916")
# curve bands are built on a transformed scale (2026-09-17); see BAND SCALES.
# BAND_SCALE_MODE=natural reproduces the symmetric natural-scale bands exactly.
BAND_SCALE_MODE <- Sys.getenv("BAND_SCALE_MODE") %||% "transformed"
if (!BAND_SCALE_MODE %in% c("transformed", "natural"))
  stop("BAND_SCALE_MODE must be 'transformed' or 'natural', not '", BAND_SCALE_MODE, "'")
ALLOW_SHORT <- identical(Sys.getenv("ALLOW_SHORT"), "1")
# replicate SDs between replicate mean and estimate before the report is stamped
# NOT QUOTABLE (see CENTRING below) -- a floor for SEVERE displacement, not a knob
CENTRE_TOL <- 1
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)

L <- character(0); viol <- character(0)
add  <- function(fmt, ...) { l <- sprintf(fmt, ...); cat(l, "\n"); L <<- c(L, l) }
flag <- function(fmt, ...) { m <- sprintf(fmt, ...); viol <<- c(viol, m); add("  ** %s", m) }

add("hier_boot_merge.R (task B) run on %s", format(Sys.time()))
for (s in c("hier_boot_merge.R", "hier_boot_lib.R", "hier_boot_chunk.R", "hier_fit_lib.R"))
  if (file.exists(s)) add("script : %-20s md5 %s", s, tools::md5sum(s))
add("slurm  : job %s | alpha %.3f | MC resamples %d | MC seed %d", Sys.getenv("SLURM_JOB_ID", "n/a"), ALPHA, MC_R, MC_SEED)

# ---- collect ---------------------------------------------------------------
REPS <- file.path(OUTB, "reps")
fs <- if (dir.exists(REPS)) sort(list.files(REPS, "^rep_[0-9]+[.]rds$", full.names = TRUE)) else character(0)

# ---- EXCLUDE_REPS / REPLACEMENT_REPS: replacement BY DECISION (2026-09-16) ----
# Bootstrap decision 2 (Ben, 16 Sep morning) was: quote n_ok, never redraw. For
# PRIMARY_bal Ben then decided otherwise (16 Sep evening): drop replicate 185,
# whose A1 event fit did not converge, and draw 501 and 502 so that every
# quantity rests on 500 replicates. Replacement conditions the ensemble on
# convergence, so it is NEVER implicit: the removed ids and the ids replacing
# them are named, each removed replicate's own outcome is quoted from its file,
# and a reason is required. Without these variables nothing here changes, and
# the same files re-merge to the decision-2 ensemble by excluding the
# replacements instead.
REPLACE_NOTE <- NULL
parse_ids <- function(v) {
  s <- trimws(Sys.getenv(v))
  if (!nzchar(s)) return(integer(0))
  suppressWarnings(as.integer(strsplit(s, "[, ]+")[[1]]))
}
EXCL <- parse_ids("EXCLUDE_REPS"); REPL <- parse_ids("REPLACEMENT_REPS")
EXCL_WHY <- Sys.getenv("EXCLUDE_REASON")
if (length(EXCL) || length(REPL)) {
  ids <- as.integer(sub("^rep_0*([0-9]+)[.]rds$", "\\1", basename(fs)))
  problems <- c(
    if (anyNA(EXCL) || anyNA(REPL)) "EXCLUDE_REPS and REPLACEMENT_REPS must be comma-separated replicate ids",
    if (length(REPL) && !length(EXCL)) "REPLACEMENT_REPS names replacements, but EXCLUDE_REPS names nothing they replace",
    if (length(EXCL) && !nzchar(EXCL_WHY)) "EXCLUDE_REASON is empty -- removing a replicate must say why",
    if (length(setdiff(EXCL, ids))) sprintf("excluded replicate(s) not on disk: %s",
                                            paste(setdiff(EXCL, ids), collapse = ", ")),
    if (length(setdiff(REPL, ids))) sprintf("replacement replicate(s) not on disk: %s",
                                            paste(setdiff(REPL, ids), collapse = ", ")),
    if (length(intersect(EXCL, REPL))) "a replicate cannot be both excluded and a replacement")
  if (length(problems)) {
    add(""); add("EXCLUSION / REPLACEMENT REFUSED:")
    for (p in problems) add("  - %s", p)
    writeLines(L, file.path(OUT, "hier_boot_report.txt"))
    quit(save = "no", status = 1)
  }
  add(""); add("=== replicates removed and replaced BY DECISION ===")
  add("  on disk: %d replicate files, ids %d-%d", length(fs), min(ids), max(ids))
  for (e in EXCL) {
    x <- tryCatch(readRDS(fs[ids == e]), error = function(err) list(ok = FALSE, reason = "unreadable"))
    bad_ev <- if (length(x$event_ok)) names(x$event_ok)[!vapply(x$event_ok, isTRUE, TRUE)] else character(0)
    why <- if (!isTRUE(x$ok)) x$reason %||% "failed, no reason recorded" else
      if (length(bad_ev)) sprintf("main fits converged; event fit(s) did not: %s", paste(bad_ev, collapse = ", ")) else
      "SUCCEEDED IN FULL"
    add("  removed      rep %d: %s", e, why)
    if (identical(why, "SUCCEEDED IN FULL"))
      flag("replicate %d was removed although every one of its fits converged", e)
  }
  for (r in REPL) {
    x <- tryCatch(readRDS(fs[ids == r]), error = function(err) list(ok = FALSE, reason = "unreadable"))
    bad_ev <- if (length(x$event_ok)) names(x$event_ok)[!vapply(x$event_ok, isTRUE, TRUE)] else character(0)
    add("  replacement  rep %d: %s", r, if (!isTRUE(x$ok)) paste("FAILED --", x$reason %||% "?") else
        if (length(bad_ev)) sprintf("main fits ok, event fit(s) FAILED: %s", paste(bad_ev, collapse = ", ")) else "ok, all fits converged")
  }
  add("  reason: %s", EXCL_WHY)
  add("  Replacement conditions the ensemble on convergence: report it beside n.")
  REPLACE_NOTE <- sprintf("replicate(s) %s removed%s by decision",
                          paste(EXCL, collapse = ", "),
                          if (length(REPL)) sprintf(" and replaced by %s", paste(REPL, collapse = ", ")) else "")
  fs <- fs[!ids %in% EXCL]
}
# MORE files than B is refused, never merged. Until 16 Sep an array never wrote
# past B, so nothing checked. Now bootstrap_case_full/ holds replicates 1-502, and
# a plain re-merge declaring BOOT_B=500 would silently band 501 successful
# replicates. Name the extra ones in EXCLUDE_REPS, or declare the size you mean.
if (length(fs) > B) {
  add(""); add("REFUSING: %d replicate files on disk but BOOT_B is %d.", length(fs), B)
  add("Extra replicates are never merged silently. Name the ones to leave out in")
  add("EXCLUDE_REPS (with EXCLUDE_REASON), or set BOOT_B to the ensemble you mean.")
  writeLines(L, file.path(OUT, "hier_boot_report.txt"))
  quit(save = "no", status = 1)
}
add(""); add("=== ensemble ===")
add("  replicate files on disk: %d of %d", length(fs), B)
if (!length(fs)) stop("no replicate files in ", REPS)
RL <- lapply(fs, function(f) tryCatch(readRDS(f), error = function(e) list(ok = FALSE, reason = "unreadable")))
ok <- vapply(RL, function(x) isTRUE(x$ok), TRUE)
n_ok <- sum(ok)
# WHICH BOOTSTRAP. hier_boot_chunk.R stamps every replicate with its mode and
# writes .boot_mode; replicates from before 2026-09-15 carry neither and are
# parametric. A reps/ holding two kinds is refused: merged, they are one band
# about neither.
MK <- file.path(OUTB, ".boot_mode")
MODE_LINE <- if (file.exists(MK)) readLines(MK, n = 1L, warn = FALSE) else
  "mode=parametric (no .boot_mode marker -- written before 2026-09-15)"
BOOT_MODE <- sub("^mode=([a-z]+).*$", "\\1", MODE_LINE)
add("  bootstrap: %s", MODE_LINE)
rep_modes <- vapply(RL, function(x) {
  if (!is.null(x$mode)) x$mode else if (identical(x$reason, "unreadable")) BOOT_MODE else "parametric"
}, character(1))
if (any(rep_modes != BOOT_MODE)) {
  tm <- table(rep_modes)
  add(""); add("REFUSING: reps/ is marked %s but holds %s", BOOT_MODE,
               paste(sprintf("%d %s", as.integer(tm), names(tm)), collapse = " + "))
  add("One directory, one bootstrap. Point BOOT_OUT at the ensemble to merge.")
  writeLines(L, file.path(OUT, "hier_boot_report.txt"))
  quit(save = "no", status = 1)
}
reasons <- vapply(RL[!ok], function(x) x$reason %||% "unknown", character(1))
cls <- function(pat) sum(grepl(pat, reasons))
add("  n_ok %d | failed %d", n_ok, sum(!ok))
add("    inconsistent simulated panel : %d", cls("^inconsistent"))
add("    refit errored                : %d", cls("^error:"))
add("    refit did not converge       : %d", cls("did not converge"))
if (length(reasons)) {
  u <- unique(reasons)
  for (r in utils::head(u, 5)) add("    e.g. %s", substr(r, 1, 96))
}
add("  QUOTE n_ok (%d), never B (%d).", n_ok, B)
failed_ids <- sub("^rep_0*([0-9]+)[.]rds$", "\\1", basename(fs[!ok]))
if (length(failed_ids)) add("  failed replicates: %s", paste(failed_ids, collapse = ", "))

# ---- ACCEPT_N_OK: finalising a short ensemble BY DECISION (2026-09-15) --------
# Resubmitting fixes a MISSING replicate. It cannot fix a FAILED one: replicate r
# is seeded BOOT_SEED + r and its file already exists, so it is skipped -- and a
# rerun would fail the same way. The PRIMARY cell's ensemble came back n_ok 496 of
# 500, all four failures A3 refits just over the max|grad| bar, and Ben chose to
# finalise at 496 and quote it that way (the M2 bootstrap's precedent: n_ok 495 of
# 500). Replacing the four with fresh seeds was rejected: it keeps only draws that
# converge, which conditions the bands on convergence.
#
# So acceptance is a recorded choice, never a tolerance. It needs the EXACT n_ok
# being accepted, all B replicate files on disk (missing ones are resubmitted, not
# accepted), every failure a non-convergence (an error or an inconsistent panel is
# the machinery, not the model), and a reason, which goes into the report. Then the
# bands are final and every page quotes n_ok.
ACCEPT <- Sys.getenv("ACCEPT_N_OK")
ACCEPT_WHY <- Sys.getenv("ACCEPT_REASON")
accepted <- FALSE
if (n_ok < B && nzchar(ACCEPT)) {
  why_not <- c(
    if (!identical(suppressWarnings(as.integer(ACCEPT)), n_ok))
      sprintf("ACCEPT_N_OK=%s, but this ensemble has n_ok %d", ACCEPT, n_ok),
    if (length(fs) != B)
      sprintf("%d replicate files on disk, not %d -- missing replicates are resubmitted, never accepted", length(fs), B),
    if (!all(grepl("did not converge", reasons)))
      "a failure other than non-convergence (an error or an inconsistent panel) -- that is never accepted this way",
    if (!nzchar(ACCEPT_WHY))
      "ACCEPT_REASON is empty -- the report must say why the ensemble was finalised short")
  if (length(why_not)) {
    add(""); add("ACCEPT_N_OK REFUSED:")
    for (w in why_not) add("  - %s", w)
    writeLines(L, file.path(OUT, "hier_boot_report.txt"))
    quit(save = "no", status = 1)
  }
  accepted <- TRUE
  add("")
  add("ACCEPTED SHORT ENSEMBLE, BY DECISION: n_ok %d of B %d; all %d failures are non-convergence.",
      n_ok, B, sum(!ok))
  add("  reason: %s", ACCEPT_WHY)
  add("  These bands ARE final. Quote n_ok = %d of B = %d.", n_ok, B)
}
if (n_ok < B && !accepted) {
  if (!ALLOW_SHORT) {
    add("")
    add("REFUSING to merge a short ensemble. %d of %d replicates succeeded.", n_ok, B)
    add("Bands from a short ensemble are narrower than earned and nothing")
    add("downstream would say so. The array is resumable and skips finished")
    add("replicates -- just resubmit it. To inspect a partial run deliberately,")
    add("set ALLOW_SHORT=1; the report will then say the bands are not final.")
    writeLines(L, file.path(OUT, "hier_boot_report.txt"))
    quit(save = "no", status = 1)
  }
  flag("SHORT ENSEMBLE: %d of %d. These bands are NOT final and must not be quoted.", n_ok, B)
}

# ---- point estimates from the actual fit -----------------------------------
H <- readRDS(PANEL); FF <- readRDS(FITSF)
BS <- FF$bases; EPS <- FF$eps %||% 1e-6

# ---- provenance the report must carry (decision 1, 2026-09-16) --------------
# A band is only interpretable against the panel it was drawn from. Decision 1
# requires the convention, the panel md5, n_ok and the centring check to appear
# in this report, so a table lifted from it can be traced without the job log.
BAL_RULE <- attr(H, "balance_rule") %||%
  "not recorded -- a pre-2026-09-15 panel (A3's zero class is M_S == 0 exactly, A4 drops M_S <= eps)"
add(""); add("=== provenance ===")
add("  panel     : %s", PANEL)
add("  panel md5 : %s", tools::md5sum(PANEL))
add("  balance   : %s", BAL_RULE)
if (!is.null(attr(H, "balance_cells_md5")))
  add("  cells md5 : %s", attr(H, "balance_cells_md5"))
add("  n_ok      : %d of B %d%s", n_ok, B, if (accepted) " (ACCEPTED by decision)" else "")
if (!is.null(REPLACE_NOTE)) add("  replaced  : %s", REPLACE_NOTE)
# hier_build.R writes balance_rule as a DESCRIPTIVE string that begins with the
# rule's NAME -- "either: M <= 1e-06 at $0 or $1 (2026-09-15); panel streams at
# $1; P3 cells md5 ..." -- so compare the leading token, not the whole string.
# An equality test against "either" flags the correct panel, which is how this
# was first written and what the 12080858 merge reported. Taking the token with
# sub() rather than a \b pattern keeps it independent of the regex engine.
BAL_NAME <- sub("[^[:alnum:]_].*$", "", unname(BAL_RULE))
add("  rule name : %s", BAL_NAME)
add("  bands     : %s (log for dollar curves, logit for [0, 1] curves; see BAND SCALES)", BAND_SCALE_MODE)
if (!identical(BAL_NAME, "either"))
  flag(paste("this panel's balance convention is '%s', which is not the adopted 'either'",
             "(balanced iff M <= eps at $0 OR $1) -- these bands are not on the paper's panel"),
       BAL_RULE)
ref_lvl <- levels(H$role)[1]
GRID <- attach_bases(data.frame(
  t_num = seq_len(NW), tenure = median(H$tenure, na.rm = TRUE),
  ETHPRICE_z = 0, T6MFF_z = 0,
  role = factor(ref_lvl, levels = levels(H$role)),
  wallet_episode = factor(levels(H$wallet_episode)[1], levels = levels(H$wallet_episode)),
  log_amount_c = 0, stringsAsFactors = FALSE), BS)
HAT <- boot_quantities(FF$fits, H, GRID, BS, EPS, NW)

# ---- assemble replicate arrays ---------------------------------------------
CN <- names(HAT$curves)
star <- lapply(CN, function(nm)
  do.call(cbind, lapply(RL[ok], function(x) x$curves[[nm]])))
names(star) <- CN
hstar <- do.call(cbind, lapply(RL[ok], function(x) x$headline))
sstar <- do.call(cbind, lapply(RL[ok], function(x) x$spreads))

# THE MC ERROR OF c IS SEEDED (2026-09-16). c itself is exact given the replicates;
# its MC error comes from resampling them MC_R times. Unseeded, two merges of the
# same 499 replicates printed MC errors up to 0.006 apart -- noise in every
# before/after comparison, and a printed number no rerun reproduces. Each band
# draws from its OWN seed, derived from MC_SEED and the band's name, so adding,
# dropping or reordering a band never moves another band's MC error. The global
# RNG state is put back afterwards so nothing else in this script is disturbed.
band_seed <- function(name) {
  cp <- utf8ToInt(name)
  as.integer((MC_SEED + sum(cp * seq_along(cp))) %% .Machine$integer.max)
}
sup_t <- function(M, hat, name) {
  sdv <- apply(M, 1L, sd, na.rm = TRUE)
  k <- is.finite(sdv) & sdv > 0
  if (!any(k)) return(list(c = NA_real_, mcse = NA_real_, sd = sdv))
  Z <- abs(M[k, , drop = FALSE] - hat[k]) / sdv[k]
  mx <- apply(Z, 2L, max, na.rm = TRUE); n <- length(mx)
  cj <- unname(quantile(mx, 1 - ALPHA, na.rm = TRUE))
  had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  if (had) old_seed <- get(".Random.seed", envir = globalenv(), inherits = FALSE)
  set.seed(band_seed(name))
  rs <- vapply(seq_len(MC_R), function(i)
    unname(quantile(mx[sample.int(n, n, replace = TRUE)], 1 - ALPHA, na.rm = TRUE)), numeric(1))
  if (had) assign(".Random.seed", old_seed, envir = globalenv()) else
    rm(".Random.seed", envir = globalenv())
  list(c = cj, mcse = sd(rs), sd = sdv)
}

# ---- BAND SCALES (Ben, 2026-09-17) -------------------------------------------
# A sup-t band is estimate +/- c * SD, symmetric on whatever scale it is built.
# Built on the natural scale, FIVE of the twelve curves in the n = 500 ensemble
# (boot_full_500) left their own support: both dollar throughput medians and
# median M_S below 0, omega below 0, q_E above 1. So each band is built on the
# scale where its quantity is unbounded and transformed back: LOG for the dollar
# curves, LOGIT for every curve that lives in [0, 1]. ONE rule by kind of
# quantity -- not per curve by whether its band happened to cross a boundary,
# which would make the scale depend on the result.
#
# The logit needs every value strictly inside (0, 1). Where the estimate or any
# replicate sits at a boundary -- median M_S's estimate reaches the numerical
# floor of 1e-12 late in the sample -- the logit would turn a floor artifact
# into a band (1e-12 and 1e-6 are 14 logit units apart and both mean zero), so
# that curve keeps its natural-scale band INTERSECTED with [0, 1]. Intersecting
# a band with a set the true value cannot leave never lowers its coverage. The
# same holds for a log curve with a value <= 0. The report names every curve's
# scale and the reason for any fallback.
#
# BAND_SCALE_MODE=natural reproduces the old symmetric bands bit for bit: the
# identity path does exactly the old arithmetic and the seeds are unchanged.
LOGIT_FLOOR <- 1e-9
BAND_SCALE <- c(E_A_Ether = "log", E_A_Stablecoin = "log",
                p = "logit", rho = "logit", omega = "logit", q_S = "logit", q_E = "logit",
                Pr_M_0 = "logit", Pr_M_1 = "logit", Pr_M_lt_0.1 = "logit",
                median_M = "logit", Pr_D = "logit")
pick_scale <- function(nm, M, hat) {
  if (identical(BAND_SCALE_MODE, "natural"))
    return(list(scale = "natural", why = "", lo = -Inf, hi = Inf))
  want <- if (nm %in% names(BAND_SCALE)) BAND_SCALE[[nm]] else "natural"
  v <- c(as.numeric(M), as.numeric(hat)); v <- v[is.finite(v)]
  if (identical(want, "log")) {
    nb <- sum(v <= 0)
    if (nb) return(list(scale = "natural, truncated at 0",
                        why = sprintf("%d value(s) <= 0, so the log is undefined", nb), lo = 0, hi = Inf))
    return(list(scale = "log", why = "", lo = 0, hi = Inf))
  }
  if (identical(want, "logit")) {
    nb <- sum(v < LOGIT_FLOOR | v > 1 - LOGIT_FLOOR)
    if (nb) return(list(scale = "natural, truncated to [0, 1]",
                        why = sprintf("%d value(s) within %g of 0 or 1, where the logit amplifies a numerical floor", nb, LOGIT_FLOOR),
                        lo = 0, hi = 1))
    return(list(scale = "logit", why = "", lo = 0, hi = 1))
  }
  list(scale = "natural", why = "no band scale registered for this curve", lo = -Inf, hi = Inf)
}
fwd <- function(x, s) if (identical(s, "log")) log(x) else if (identical(s, "logit")) qlogis(x) else x
bwd <- function(x, s) if (identical(s, "log")) exp(x) else if (identical(s, "logit")) plogis(x) else x
# the band on its own scale, transformed back, then intersected with the support
band_bounds <- function(hat, sd_s, c, sc) {
  hs <- fwd(hat, sc$scale)
  list(lo = pmax(bwd(hs - c * sd_s, sc$scale), sc$lo),
       hi = pmin(bwd(hs + c * sd_s, sc$scale), sc$hi))
}

# ---- per-curve bands -------------------------------------------------------
add(""); add("=== per-curve sup-t bands (band scale mode: %s) ===", BAND_SCALE_MODE)
add("  %-15s %-28s %9s %10s %9s %14s", "curve", "band scale", "c_joint", "MC error", "max SD*", "median |bias|*")
CURVE_OUT <- list(); CENTRE <- character(0); SCALES <- list()
for (nm in CN) {
  hat <- HAT$curves[[nm]]
  sc <- pick_scale(nm, star[[nm]], hat); SCALES[[nm]] <- sc
  Ms <- fwd(star[[nm]], sc$scale); hs <- fwd(hat, sc$scale)
  st <- sup_t(Ms, hs, paste0("curve:", nm))
  # a sup-t band always contains its own curve; a displaced ensemble shows up as
  # a large c instead, so the displacement is measured directly -- on the scale
  # the band is built on
  bmean_s <- rowMeans(Ms, na.rm = TRUE)
  bias_sd <- ifelse(is.finite(st$sd) & st$sd > 0, (bmean_s - hs) / st$sd, NA_real_)
  med_bias <- if (any(is.finite(bias_sd))) median(abs(bias_sd), na.rm = TRUE) else NA_real_
  bb <- band_bounds(hat, st$sd, st$c, sc)
  CURVE_OUT[[nm]] <- data.frame(curve = nm, week = seq_len(NW),
    estimate = hat, boot_sd = apply(star[[nm]], 1L, sd, na.rm = TRUE),
    lo = bb$lo, hi = bb$hi,
    c_joint = st$c, c_joint_mcse = st$mcse,
    boot_mean = rowMeans(star[[nm]], na.rm = TRUE), bias_in_sd = bias_sd,
    band_scale = sc$scale, boot_sd_band_scale = st$sd, stringsAsFactors = FALSE)
  add("  %-15s %-28s %9.4f %10.4f %9.4g %11.2f sd", nm, sc$scale, st$c, st$mcse, max(st$sd, na.rm = TRUE), med_bias)
  if (is.finite(st$mcse) && is.finite(st$c) && st$mcse > 0.25 * st$c)
    flag("%s: MC error %.4f is large against c = %.4f -- more replicates needed", nm, st$mcse, st$c)
  if (is.finite(med_bias) && med_bias > CENTRE_TOL)
    CENTRE <- c(CENTRE, sprintf(
      "curve %s: replicate mean sits a median %.2f replicate SDs from the estimate across weeks", nm, med_bias))
}
add("  * on the band scale. boot_sd in hier_boot_curves.csv is the natural-scale SD;")
add("    boot_sd_band_scale is the SD the band was built from.")
fb <- Filter(function(s) nzchar(s$why), SCALES)
if (length(fb)) {
  add("  band scale fallbacks:")
  for (nm in names(fb)) add("    %-15s %s -- %s", nm, fb[[nm]]$scale, fb[[nm]]$why)
}
write.csv(do.call(rbind, CURVE_OUT), file.path(OUT, "hier_boot_curves.csv"), row.names = FALSE)

# ---- the JOINT stablecoin band ---------------------------------------------
# The five curves the spec names, overridable so the set is a stated choice rather than a silent
# edit (2026-09-24: median_M -> Pr_M_0, because the median falls into the lower tail of the
# interior beta by 2023 -- 1e-12 at week 260 -- and its natural-scale band collapses with it).
# An unknown name STOPS: dropping it would quietly shrink the family the band covers, and a
# 4-curve band is not the 5-curve band the paper claims.
JOINT <- strsplit(Sys.getenv("JOINT_CURVES") %||% "q_S,E_A_Stablecoin,Pr_M_lt_0.1,median_M,Pr_D",
                  ",")[[1]]
JOINT <- trimws(JOINT)
if (length(setdiff(JOINT, names(SCALES))))
  stop("JOINT_CURVES names curve(s) this merge did not build: ",
       paste(setdiff(JOINT, names(SCALES)), collapse = ", "),
       "\n  available: ", paste(names(SCALES), collapse = ", "))
add(""); add("=== joint sup-t band over the %d stablecoin curves ===", length(JOINT))
add("  %s", paste(sprintf("%s (%s)", JOINT, vapply(JOINT, function(k) SCALES[[k]]$scale, "")), collapse = ", "))
Mj <- do.call(rbind, lapply(JOINT, function(k) fwd(star[[k]], SCALES[[k]]$scale)))
hj <- unlist(lapply(JOINT, function(k) fwd(HAT$curves[[k]], SCALES[[k]]$scale)), use.names = FALSE)
stj <- sup_t(Mj, hj, "joint:stablecoin_curves")
add("  c_joint %.4f | MC error %.4f | over %d points (%d curves x %d weeks)",
    stj$c, stj$mcse, length(hj), length(JOINT), NW)
add("  Curves are standardised per point, on each curve's band scale, before the max,")
add("  so a probability and a dollar amount contribute comparably.")
JB <- do.call(rbind, lapply(seq_along(JOINT), function(i) {
  k <- ((i - 1) * NW + 1):(i * NW); nm <- JOINT[i]; sc <- SCALES[[nm]]; hat <- HAT$curves[[nm]]
  bb <- band_bounds(hat, stj$sd[k], stj$c, sc)
  data.frame(curve = nm, week = seq_len(NW), estimate = hat,
             boot_sd = apply(star[[nm]], 1L, sd, na.rm = TRUE),
             lo = bb$lo, hi = bb$hi,
             c_joint = stj$c, c_joint_mcse = stj$mcse,
             band_scale = sc$scale, boot_sd_band_scale = stj$sd[k], stringsAsFactors = FALSE) }))
write.csv(JB, file.path(OUT, "hier_boot_joint_stablecoin.csv"), row.names = FALSE)

# ---- headline percentile intervals -----------------------------------------
add(""); add("=== headline quantities, percentile intervals ===")
HQ <- do.call(rbind, lapply(rownames(hstar), function(nm) {
  v <- hstar[nm, ]; q <- unname(quantile(v, c(ALPHA/2, 1 - ALPHA/2), na.rm = TRUE))
  hatv <- unname(HAT$headline[nm]); bm <- mean(v, na.rm = TRUE); bsd <- sd(v, na.rm = TRUE)
  data.frame(quantity = nm, estimate = hatv, boot_mean = bm,
             boot_sd = bsd, pct_lo = q[1], pct_hi = q[2],
             bas_lo = 2 * hatv - q[2], bas_hi = 2 * hatv - q[1],
             bias_in_sd = if (is.finite(bsd) && bsd > 0) (bm - hatv) / bsd else NA_real_,
             estimate_inside = if (is.finite(hatv) && all(is.finite(q))) hatv >= q[1] && hatv <= q[2] else NA,
             stringsAsFactors = FALSE) }))
for (i in seq_len(nrow(HQ))) {
  out_i <- isFALSE(HQ$estimate_inside[i])
  add("  %-22s %12.5f  [%12.5f, %12.5f]%s", HQ$quantity[i], HQ$estimate[i], HQ$pct_lo[i], HQ$pct_hi[i],
      if (out_i) "  <- OUTSIDE its own interval" else "")
  if (out_i || (is.finite(HQ$bias_in_sd[i]) && abs(HQ$bias_in_sd[i]) > CENTRE_TOL))
    CENTRE <- c(CENTRE, sprintf("headline %s: estimate %.5g, replicate mean %.5g (%+.1f replicate SDs)%s",
      HQ$quantity[i], HQ$estimate[i], HQ$boot_mean[i], HQ$bias_in_sd[i],
      if (out_i) ", OUTSIDE its percentile interval" else ""))
}
write.csv(HQ, file.path(OUT, "hier_boot_headline.csv"), row.names = FALSE)

# ---- random-effect spreads: the replicate-mean/fit ratio --------------------
add(""); add("=== random-effect spreads: replicate mean / fit ===")
add("  %-26s %9s %9s %7s   %-24s", "spread", "fit", "rep mean", "ratio", "interval to read")
SP <- do.call(rbind, lapply(rownames(sstar), function(nm) {
  v <- sstar[nm, ]; hatv <- unname(HAT$spreads[nm])
  q <- unname(quantile(v, c(ALPHA/2, 1 - ALPHA/2), na.rm = TRUE))
  rat <- mean(v, na.rm = TRUE) / hatv
  off <- is.finite(rat) && abs(rat - 1) > 0.05
  data.frame(spread = nm, fit = hatv, rep_mean = mean(v, na.rm = TRUE), ratio = rat,
             pct_lo = q[1], pct_hi = q[2], bas_lo = 2 * hatv - q[2], bas_hi = 2 * hatv - q[1],
             ratio_flagged = off, stringsAsFactors = FALSE) }))
for (i in seq_len(nrow(SP))) {
  add("  %-26s %9.4f %9.4f %7.3f   %s", SP$spread[i], SP$fit[i], SP$rep_mean[i], SP$ratio[i],
      if (isTRUE(SP$ratio_flagged[i])) "FLAGGED, outside [0.95, 1.05]" else "ok")
  if (isTRUE(SP$ratio_flagged[i]))
    flag("spread %s has replicate-mean/fit %.3f, outside [0.95, 1.05] -- the ensemble does not reproduce this spread",
         SP$spread[i], SP$ratio[i])
}
add("  Every interval above and below is a PERCENTILE interval (decision 1, 2026-09-16).")
write.csv(SP, file.path(OUT, "hier_boot_spreads.csv"), row.names = FALSE)

# ---- ROLE CONTRASTS and EVENT SHIFTS (decision 1, 2026-09-16) ---------------
# Both are FIXED EFFECTS of fits the replicate already ran, so both are
# percentile intervals over the stored coefficient vectors and nothing here
# refits anything. Replicates written before boot_fixef() existed carry no
# coefs, and this whole section then says so and emits nothing rather than
# quietly banding a subset.
hat_cf <- lapply(FF$fits, boot_fixef)

pct_rows <- function(M, hat) {
  qn <- function(z, p) unname(stats::quantile(z, p, na.rm = TRUE))
  sdv <- apply(M, 1L, stats::sd, na.rm = TRUE)
  bmn <- apply(M, 1L, mean, na.rm = TRUE)
  lo  <- apply(M, 1L, qn, ALPHA / 2)
  hi  <- apply(M, 1L, qn, 1 - ALPHA / 2)
  data.frame(term = rownames(M), estimate = unname(hat),
             boot_mean = bmn, boot_sd = sdv, pct_lo = lo, pct_hi = hi,
             n_used = apply(M, 1L, function(z) sum(is.finite(z))),
             bias_in_sd = ifelse(is.finite(sdv) & sdv > 0, (bmn - unname(hat)) / sdv, NA_real_),
             estimate_inside = is.finite(lo) & is.finite(hi) &
                               unname(hat) >= lo & unname(hat) <= hi,
             stringsAsFactors = FALSE, row.names = NULL)
}
# align by NAME, never by position: a resample can leave a role level with no
# identifiable cells in a subset, and that coefficient must come back NA rather
# than shifting every later name up by one
pick <- function(reps, getter, nm) {
  do.call(cbind, lapply(reps, function(x) {
    v <- getter(x)
    if (is.null(v)) return(stats::setNames(rep(NA_real_, length(nm)), nm))
    v[nm]
  }))
}

RLok <- RL[ok]
has_cf <- vapply(RLok, function(x) !is.null(x$coefs), TRUE)
add(""); add("=== role contrasts: percentile intervals ===")
if (!any(has_cf)) {
  add("  none of the %d successful replicates carries fixed effects -- this ensemble", n_ok)
  add("  predates the coefficient store, so no role-contrast bands are emitted.")
  flag("no role-contrast bands: the replicates carry no fixed effects (pre-decision-1 ensemble)")
} else {
  if (!all(has_cf))
    flag("%d of %d successful replicates carry no fixed effects -- role bands would mix two ensembles",
         sum(!has_cf), n_ok)
  RCL <- list()
  for (k in names(hat_cf)) {
    nmk <- names(hat_cf[[k]])
    rk <- nmk[grepl("role", nmk, fixed = TRUE)]
    if (!length(rk)) next
    M <- pick(RLok[has_cf], function(x) x$coefs[[k]], rk)
    rownames(M) <- rk
    d <- pct_rows(M, hat_cf[[k]][rk]); d$fit <- k
    RCL[[k]] <- d[, c("fit", setdiff(names(d), "fit"))]
  }
  RC <- do.call(rbind, RCL)
  add("  %d contrasts over %d replicates; %d of them exclude zero",
      nrow(RC), sum(has_cf), sum(RC$pct_lo > 0 | RC$pct_hi < 0, na.rm = TRUE))
  out_rc <- which(!RC$estimate_inside)
  if (length(out_rc)) for (i in out_rc)
    CENTRE <- c(CENTRE, sprintf("role contrast %s %s: estimate %.4f outside its percentile interval [%.4f, %.4f]",
                                RC$fit[i], RC$term[i], RC$estimate[i], RC$pct_lo[i], RC$pct_hi[i]))
  add("  every estimate inside its own interval: %s", all(RC$estimate_inside))
  write.csv(RC, file.path(OUT, "hier_boot_role_contrasts.csv"), row.names = FALSE)
}

# ---- the 18 stablecoin event coefficients and their joint sup-t band --------
ESF <- Sys.getenv("EVENT_SHIFTS") %||% file.path(dirname(normalizePath(PANEL, mustWork = FALSE)),
                                                 "hier_event_shifts.csv")
has_ev <- vapply(RLok, function(x) !is.null(x$event_coefs) && length(x$event_coefs) > 0L, TRUE)
ev_all <- vapply(RLok, function(x) {
  if (is.null(x$event_ok) || !length(x$event_ok)) return(FALSE)
  all(vapply(x$event_ok, isTRUE, TRUE)) && length(x$event_ok) == 4L
}, TRUE)
add(""); add("=== event shifts: percentile intervals and the joint band over the 18 ===")
if (!any(has_ev)) {
  add("  no replicate carries event fits (BOOT_EVENTS was not 1) -- no event bands emitted.")
  add("  hier_event_shifts.csv keeps its EMPTY sup-t columns.")
} else if (!file.exists(ESF)) {
  flag("replicates carry event fits but %s is missing -- cannot check the specification or", ESF)
  add("  read the point estimates, so no event bands are emitted.")
} else {
  ES <- utils::read.csv(ESF, stringsAsFactors = FALSE)
  ES$fit <- trimws(ES$fit); ES$term <- trimws(ES$term)
  n_ev <- sum(ev_all)
  add("  event ensemble: %d of %d successful replicates had ALL FOUR event fits converge", n_ev, n_ok)
  for (k in c("A1", "A2", "A3", "A4")) {
    cnt <- sum(vapply(RLok, function(x) isTRUE(x$event_ok[[k]]), TRUE), na.rm = TRUE)
    add("    %s converged in %d replicate(s)", k, cnt)
    if (cnt < n_ok) flag("%s(events) failed to converge in %d replicate(s)", k, n_ok - cnt)
  }
  if (n_ev < 2L) {
    flag("only %d replicate(s) have all four event fits -- too few for any event band", n_ev)
  } else {
    # THE GATE against the duplicated formulas: the EV-bearing coefficient names
    # the replicates produced must be exactly what hier_events.R emitted. If
    # either specification moves, these two sets diverge and nothing is written.
    RLe <- RLok[ev_all]
    bad_spec <- character(0)
    for (k in unique(ES$fit)) {
      wanted <- sort(ES$term[ES$fit == k])
      got <- sort(grep("EV", names(RLe[[1]]$event_coefs[[k]]), value = TRUE))
      if (!identical(wanted, got))
        bad_spec <- c(bad_spec, sprintf("%s: emitted %d term(s), replicates give %d; first difference '%s' vs '%s'",
          k, length(wanted), length(got),
          if (length(setdiff(wanted, got))) setdiff(wanted, got)[1] else "-",
          if (length(setdiff(got, wanted))) setdiff(got, wanted)[1] else "-"))
    }
    if (length(bad_spec)) {
      add("  SPECIFICATION MISMATCH -- refusing to emit event bands:")
      for (b in bad_spec) add("    %s", b)
      flag("the replicates' event specification does not match hier_events.R's (%d fit(s) differ)",
           length(bad_spec))
    } else {
      add("  specification gate: the replicate term names match hier_event_shifts.csv exactly")
      EVL <- list()
      for (k in unique(ES$fit)) {
        tk <- ES$term[ES$fit == k]
        M <- pick(RLe, function(x) x$event_coefs[[k]], tk)
        rownames(M) <- tk
        hk <- stats::setNames(ES$estimate[ES$fit == k], tk)
        d <- pct_rows(M, hk); d$fit <- k
        EVL[[k]] <- d
      }
      EV <- do.call(rbind, EVL)
      # the joint band: the 18 flagged coefficients, standardised per coefficient
      # before the max, exactly as the curve bands are
      is18 <- if (is.logical(ES$in_joint_18)) !is.na(ES$in_joint_18) & ES$in_joint_18
              else toupper(trimws(as.character(ES$in_joint_18))) == "TRUE"
      j18 <- ES[is18, , drop = FALSE]
      add("  %d coefficient(s) flagged in_joint_18 (spec expects 18)", nrow(j18))
      if (nrow(j18) != 18L)
        flag("%d coefficients marked in_joint_18, expected 18 (3 shifts x 6 windows)", nrow(j18))
      Mj <- do.call(rbind, lapply(seq_len(nrow(j18)), function(i) {
        v <- pick(RLe, function(x) x$event_coefs[[j18$fit[i]]], j18$term[i]); as.numeric(v) }))
      rownames(Mj) <- paste(j18$fit, j18$term, sep = ".")
      stj <- sup_t(Mj, j18$estimate, "joint:event_18")
      add("  joint sup-t over the %d stablecoin event coefficients: c_joint %.4f | MC error %.4f",
          nrow(j18), stj$c, stj$mcse)
      if (is.finite(stj$mcse) && is.finite(stj$c) && stj$mcse > 0.25 * stj$c)
        flag("event joint band: MC error %.4f is large against c = %.4f", stj$mcse, stj$c)
      key <- paste(EV$fit, EV$term)
      jkey <- paste(j18$fit, j18$term)
      m <- match(jkey, key)
      EV$in_joint_18 <- FALSE; EV$in_joint_18[m] <- TRUE
      EV$c_joint <- NA_real_; EV$c_joint[m] <- stj$c
      EV$supt_lo <- NA_real_; EV$supt_hi <- NA_real_
      EV$supt_lo[m] <- j18$estimate - stj$c * stj$sd
      EV$supt_hi[m] <- j18$estimate + stj$c * stj$sd
      EV$n_ok_event <- n_ev
      EV$label <- ES$label[match(key, paste(ES$fit, ES$term))]
      EV$event <- ES$event[match(key, paste(ES$fit, ES$term))]
      EV$placebo <- ES$placebo[match(key, paste(ES$fit, ES$term))]
      add("  of the 18, %d exclude zero on the PERCENTILE interval and %d on the JOINT band",
          sum(EV$in_joint_18 & (EV$pct_lo > 0 | EV$pct_hi < 0), na.rm = TRUE),
          sum(EV$in_joint_18 & (EV$supt_lo > 0 | EV$supt_hi < 0), na.rm = TRUE))
      out_ev <- which(EV$in_joint_18 & !EV$estimate_inside)
      if (length(out_ev)) for (i in out_ev)
        CENTRE <- c(CENTRE, sprintf("event coefficient %s %s: estimate %.4f outside its percentile interval [%.4f, %.4f]",
                                    EV$fit[i], EV$term[i], EV$estimate[i], EV$pct_lo[i], EV$pct_hi[i]))
      write.csv(EV, file.path(OUT, "hier_boot_event_shifts.csv"), row.names = FALSE)
      add("  wrote hier_boot_event_shifts.csv (hier_event_shifts.csv is left untouched)")
    }
  }
}

# ---- CENTRING (2026-09-15) ----------------------------------------------------
# The first final PRIMARY merge printed 16 headline intervals, 15 of which
# excluded their own point estimate (p 0.921 against [0.857, 0.892]), and this
# report said nothing, because nothing here compared the two. Replicates that do
# not sit on the estimate describe a different quantity: the band is not about
# the line it surrounds, whatever n_ok is and whoever accepted the ensemble. A
# failure here stamps the whole report NOT QUOTABLE on its first line.
add(""); add("=== centring: do the replicates sit on the estimates? ===")
if (length(CENTRE)) {
  for (m in CENTRE) flag("%s", m)
} else {
  add("  every headline estimate is inside its interval, within %g replicate SD of the replicate mean,", CENTRE_TOL)
  add("  and every curve's replicate mean is within a median %g SD of its estimate", CENTRE_TOL)
}

add("")
if (length(viol)) {
  add("=== %d NOTE(S)/VIOLATION(S) -- reported, not suppressed ===", length(viol))
  for (v in viol) add("  * %s", v)
} else add("=== no violations ===")
add("")
add("Quote n_ok = %d, not B = %d.", n_ok, B)
if (!is.null(REPLACE_NOTE))
  add("This ensemble includes a replacement: %s. State it beside n in the estimation section.", REPLACE_NOTE)
add("Say 'activity around the event', never 'the effect of the event'.")
if (length(CENTRE)) {
  banner <- c(sprintf("*** NOT QUOTABLE: %d centring failure(s) -- the replicates do not sit on the estimates (see 'centring').",
                      length(CENTRE)),
              "*** Accepting the ensemble size does not make these bands quotable.", "")
  L <- c(banner, L)
  cat("\n", banner[1], "\n", banner[2], "\n", sep = "")
}
writeLines(L, file.path(OUT, "hier_boot_report.txt"))
cat("\nwrote hier_boot_curves.csv, hier_boot_joint_stablecoin.csv,\n")
cat("      hier_boot_headline.csv, hier_boot_spreads.csv, hier_boot_report.txt to", OUT, "\n")
