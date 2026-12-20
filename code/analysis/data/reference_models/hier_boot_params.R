#!/usr/bin/env Rscript
# ============================================================
# hier_boot_params.R -- the A3/A4 slopes sec:5.1 quotes, with wallet-bootstrap
# percentile intervals (task 4 of the 2026-09-21 list). MERGE-ONLY: nothing is
# refitted. Every replicate already stores the full fixed-effect vector of every
# fit (boot_fixef, hier_boot_lib.R), so an interval for any term is a quantile
# over the stored vectors.
#
#   HIER_PANEL=... PARAM_POINTS=<panel>/hier_param_points.csv BOOT_OUT=<.../bootstrap_case_full>
#   OUT_DIR_A=<out> BOOT_B=500 EXCLUDE_REPS=68,185 REPLACEMENT_REPS=501,502 EXCLUDE_REASON=...
#   [OTHER_PANELS=<dir1>,<dir2>,...]  Rscript hier_boot_params.R
#
# THE TERMS (hier_fit.R: A3 and A4 share the right-hand side; A4 adds M_S):
#   lambda^{M,S}  A3 log_amount_c   log stablecoin throughput, centred within asset
#   lambda^{D,S}  A4 log_amount_c
#   chi^{D,S}     A4 M_S            imbalance magnitude in the direction model
#   A3 and A4 ETHPRICE_z and T6MFF_z
#
# THE POINT ESTIMATES are the fits' own, read from hier_param_points.csv (hier_fit.R
# writes it from the same fits the replicates bracket). As a check that the two
# sources are the same fits, the role terms must reproduce the merge's
# hier_boot_role_contrasts.csv estimates exactly, when that file is present.
#
# THE ENSEMBLE is chosen exactly as hier_boot_merge.R chooses it: the replacement
# by decision is named, each removed replicate's outcome is quoted, a reason is
# required, and more files than BOOT_B are refused rather than merged.
#
# OTHER_PANELS (the other _bal panels) have no bootstrap; their point estimates
# are tabulated beside PRIMARY's, from their own hier_param_points.csv.
# ============================================================
`%||%` <- function(a, b) {
  if (is.null(a)) return(b)
  if (is.character(a) && length(a) == 1L && (is.na(a) || !nzchar(a))) return(b)
  a
}
PANEL <- Sys.getenv("HIER_PANEL") %||% "hier_panel.rds"
PP    <- Sys.getenv("PARAM_POINTS") %||% file.path(dirname(PANEL), "hier_param_points.csv")
OUTB  <- Sys.getenv("BOOT_OUT") %||% "bootstrap"
OUT   <- Sys.getenv("OUT_DIR_A") %||% dirname(normalizePath(PANEL, mustWork = FALSE))
B     <- as.integer(Sys.getenv("BOOT_B") %||% "500")
ALPHA <- as.numeric(Sys.getenv("ALPHA") %||% "0.05")
ROLEF <- Sys.getenv("ROLE_CONTRASTS_CSV")
OTHER <- Sys.getenv("OTHER_PANELS")
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)

TERMS <- data.frame(
  fit    = c("A3", "A3", "A3", "A4", "A4", "A4", "A4"),
  term   = c("log_amount_c", "ETHPRICE_z", "T6MFF_z", "log_amount_c", "M_S", "ETHPRICE_z", "T6MFF_z"),
  symbol = c("lambda^{M,S}", "A3 ETHPRICE slope", "A3 T6MFF slope", "lambda^{D,S}", "chi^{D,S}",
             "A4 ETHPRICE slope", "A4 T6MFF slope"),
  stringsAsFactors = FALSE)

# THE PARTICIPATION AND THROUGHPUT MACRO SLOPES (2026-09-24). tab:hier_headline prints the first
# six of these with no interval; A1's both_assets and single_is_stablecoin terms are pooled too,
# for completeness, though the paper does not print them. Nothing is refitted: A1 and A2 are in
# every replicate's stored fixed-effect vector exactly as A3 and A4 are, so these are quantiles
# over vectors already on disk. The names are the fits' own, interaction order as hier_fit.R
# writes the formula (stage:ETHPRICE_z -> "stageX:ETHPRICE_z"); a name that does not match is not
# silently skipped -- the lookup is by name, n_used falls to 0 and the run flags it.
MACRO <- data.frame(
  fit = c("A1", "A1", "A2", "A2", "A2", "A2", "A1", "A1", "A1", "A1"),
  term = c("stageoverall_activity:ETHPRICE_z", "stageoverall_activity:T6MFF_z",
           "assetStablecoin:ETHPRICE_z", "assetStablecoin:T6MFF_z",
           "assetEther:ETHPRICE_z", "assetEther:T6MFF_z",
           "stageboth_assets:ETHPRICE_z", "stageboth_assets:T6MFF_z",
           "stagesingle_is_stablecoin:ETHPRICE_z", "stagesingle_is_stablecoin:T6MFF_z"),
  symbol = c("A1 any-activity ETHPRICE", "A1 any-activity T6MFF",
             "A2 stablecoin ETHPRICE", "A2 stablecoin T6MFF",
             "A2 Ether ETHPRICE", "A2 Ether T6MFF",
             "A1 both-assets ETHPRICE", "A1 both-assets T6MFF",
             "A1 single-is-SC ETHPRICE", "A1 single-is-SC T6MFF"),
  stringsAsFactors = FALSE)
if (!identical(Sys.getenv("MACRO_SLOPES"), "0")) TERMS <- rbind(TERMS, MACRO)

L <- character(0); viol <- character(0)
add  <- function(fmt, ...) { l <- sprintf(fmt, ...); cat(l, "\n"); L <<- c(L, l) }
flag <- function(fmt, ...) { m <- sprintf(fmt, ...); viol <<- c(viol, m); add("  ** %s", m) }
done <- function(status = 0L) {
  if (length(viol)) { add(""); add("=== %d NOTE(S) -- reported, not suppressed ===", length(viol)); for (v in viol) add("  * %s", v) }
  writeLines(L, file.path(OUT, "hier_boot_params_report.txt"))
  if (status) quit(save = "no", status = status)
}

add("hier_boot_params.R (task 4) run on %s", format(Sys.time()))
if (file.exists("hier_boot_params.R")) add("script : hier_boot_params.R md5 %s", tools::md5sum("hier_boot_params.R"))
add("slurm  : job %s | alpha %.3f", Sys.getenv("SLURM_JOB_ID", "n/a"), ALPHA)

# ---- provenance: the report must carry the panel md5 and the balance rule ------
add(""); add("=== provenance ===")
if (!file.exists(PANEL)) stop("no panel at ", PANEL)
H <- readRDS(PANEL)
add("  panel     : %s", PANEL)
add("  panel md5 : %s", unname(tools::md5sum(PANEL)))
add("  source md5: %s (the joint_model_data.rds it was built from)", attr(H, "panel_md5") %||% "not recorded")
add("  balance   : %s", attr(H, "balance_rule") %||% "not recorded -- a pre-2026-09-15 panel")
rm(H)
if (!file.exists(PP)) stop("no point estimates at ", PP)
P0 <- utils::read.csv(PP, stringsAsFactors = FALSE)
P0 <- P0[P0$component == "cond", ]
add("  points    : %s (md5 %s)", PP, unname(tools::md5sum(PP)))

# ---- the ensemble, chosen exactly as the merge chooses it ----------------------
REPS <- file.path(OUTB, "reps")
fs <- if (dir.exists(REPS)) sort(list.files(REPS, "^rep_[0-9]+[.]rds$", full.names = TRUE)) else character(0)
parse_ids <- function(v) {
  s <- trimws(Sys.getenv(v)); if (!nzchar(s)) return(integer(0))
  suppressWarnings(as.integer(strsplit(s, "[, ]+")[[1]]))
}
EXCL <- parse_ids("EXCLUDE_REPS"); REPL <- parse_ids("REPLACEMENT_REPS"); WHY <- Sys.getenv("EXCLUDE_REASON")
REPLACE_NOTE <- "none"
if (length(EXCL) || length(REPL)) {
  ids <- as.integer(sub("^rep_0*([0-9]+)[.]rds$", "\\1", basename(fs)))
  problems <- c(
    if (anyNA(EXCL) || anyNA(REPL)) "EXCLUDE_REPS and REPLACEMENT_REPS must be comma-separated replicate ids",
    if (length(REPL) && !length(EXCL)) "REPLACEMENT_REPS names replacements, but EXCLUDE_REPS names nothing they replace",
    if (length(EXCL) && !nzchar(WHY)) "EXCLUDE_REASON is empty -- removing a replicate must say why",
    if (length(setdiff(EXCL, ids))) sprintf("excluded replicate(s) not on disk: %s", paste(setdiff(EXCL, ids), collapse = ", ")),
    if (length(setdiff(REPL, ids))) sprintf("replacement replicate(s) not on disk: %s", paste(setdiff(REPL, ids), collapse = ", ")),
    if (length(intersect(EXCL, REPL))) "a replicate cannot be both excluded and a replacement")
  if (length(problems)) {
    add(""); add("EXCLUSION / REPLACEMENT REFUSED:"); for (p in problems) add("  - %s", p); done(1L)
  }
  add(""); add("=== replicates removed and replaced BY DECISION ===")
  for (e in EXCL) {
    x <- tryCatch(readRDS(fs[ids == e]), error = function(err) list(ok = FALSE, reason = "unreadable"))
    add("  removed      rep %d: %s", e, if (!isTRUE(x$ok)) x$reason %||% "failed, no reason recorded" else "main fits converged")
  }
  for (r in REPL) {
    x <- tryCatch(readRDS(fs[ids == r]), error = function(err) list(ok = FALSE, reason = "unreadable"))
    add("  replacement  rep %d: %s", r, if (isTRUE(x$ok)) "ok" else paste("FAILED --", x$reason %||% "?"))
  }
  add("  reason: %s", WHY)
  REPLACE_NOTE <- sprintf("replicate(s) %s removed%s by decision", paste(EXCL, collapse = ", "),
                          if (length(REPL)) sprintf(" and replaced by %s", paste(REPL, collapse = ", ")) else "")
  fs <- fs[!ids %in% EXCL]
}
if (length(fs) > B) {
  add(""); add("REFUSING: %d replicate files on disk but BOOT_B is %d. Name the extra ones in EXCLUDE_REPS.", length(fs), B)
  done(1L)
}
RL <- lapply(fs, function(f) tryCatch(readRDS(f), error = function(e) list(ok = FALSE, reason = "unreadable")))
ok <- vapply(RL, function(x) isTRUE(x$ok), TRUE)
has_cf <- vapply(RL, function(x) isTRUE(x$ok) && !is.null(x$coefs), TRUE)
n_ok <- sum(ok)
add(""); add("=== ensemble ===")
add("  replicate files %d | n_ok %d of B %d | carrying fixed effects %d", length(fs), n_ok, B, sum(has_cf))
add("  replaced  : %s", REPLACE_NOTE)
if (!any(has_cf)) { flag("no replicate carries fixed effects -- no intervals can be formed"); done(1L) }
if (sum(has_cf) < n_ok) flag("%d successful replicate(s) carry no fixed effects", n_ok - sum(has_cf))
if (n_ok < B) flag("the ensemble is short: n_ok %d of B %d -- quote n_ok", n_ok, B)

# ---- percentile intervals, the merge's own construction -------------------------
qn <- function(z, p) unname(stats::quantile(z, p, na.rm = TRUE))
rows <- list()
for (i in seq_len(nrow(TERMS))) {
  f <- TERMS$fit[i]; tm <- TERMS$term[i]
  hat <- P0$estimate[P0$fit == f & P0$parameter == tm]
  if (length(hat) != 1L) { flag("%s %s: no point estimate in %s", f, tm, basename(PP)); next }
  # by NAME, never position; a replicate missing the term contributes NA
  z <- vapply(RL[has_cf], function(x) { v <- x$coefs[[f]]; if (is.null(v) || !tm %in% names(v)) NA_real_ else unname(v[[tm]]) }, 0)
  sdv <- stats::sd(z, na.rm = TRUE); bm <- mean(z, na.rm = TRUE)
  lo <- qn(z, ALPHA / 2); hi <- qn(z, 1 - ALPHA / 2)
  rows[[length(rows) + 1L]] <- data.frame(
    fit = f, term = tm, symbol = TERMS$symbol[i], estimate = hat, boot_mean = bm, boot_sd = sdv,
    pct_lo = lo, pct_hi = hi, n_used = sum(is.finite(z)),
    bias_in_sd = if (is.finite(sdv) && sdv > 0) (bm - hat) / sdv else NA_real_,
    estimate_inside = is.finite(lo) && is.finite(hi) && hat >= lo && hat <= hi,
    excludes_zero = is.finite(lo) && is.finite(hi) && (lo > 0 || hi < 0),
    stringsAsFactors = FALSE)
}
PT <- do.call(rbind, rows)
add(""); add("=== the slopes, n = %d ===", sum(has_cf))
add("  %-26s %-4s %-36s %11s   %-25s %6s %7s", "symbol", "fit", "term", "estimate", "95% percentile", "n", "excl 0")
for (i in seq_len(nrow(PT)))
  add("  %-26s %-4s %-36s %+11.6f   [%+.6f, %+.6f] %6d %7s", PT$symbol[i], PT$fit[i], PT$term[i], PT$estimate[i],
      PT$pct_lo[i], PT$pct_hi[i], PT$n_used[i], if (PT$excludes_zero[i]) "yes" else "no")
if (any(PT$n_used < sum(has_cf))) flag("some term is missing from some replicates (n_used below the ensemble)")
if (!all(PT$estimate_inside)) flag("an estimate lies outside its own percentile interval: %s",
                                   paste(PT$symbol[!PT$estimate_inside], collapse = ", "))
PT$n_ok <- sum(has_cf); PT$replacement <- REPLACE_NOTE
utils::write.csv(PT, file.path(OUT, "hier_boot_param_points.csv"), row.names = FALSE)

# ---- are these the fits the replicates bracket? The role terms say. -------------
if (nzchar(ROLEF) && file.exists(ROLEF)) {
  RC <- utils::read.csv(ROLEF, stringsAsFactors = FALSE)
  m <- merge(RC[, c("fit", "term", "estimate")], P0[, c("fit", "parameter", "estimate")],
             by.x = c("fit", "term"), by.y = c("fit", "parameter"), suffixes = c("_merge", "_points"))
  gap <- if (nrow(m)) max(abs(m$estimate_merge - m$estimate_points)) else NA_real_
  add(""); add("=== same fits? role terms: merge estimates vs hier_param_points.csv ===")
  add("  %d role terms matched | largest |difference| %s", nrow(m), format(gap))
  if (!nrow(m) || !is.finite(gap) || gap > 1e-10)
    flag("the point estimates and the merge's role estimates disagree (%s) -- different fits?", format(gap))
} else {
  add(""); add("(no ROLE_CONTRASTS_CSV given -- the same-fits check did not run)")
}

# ---- the other _bal panels: point estimates only, by decision -------------------
if (nzchar(OTHER)) {
  dirs <- strsplit(OTHER, ",", fixed = TRUE)[[1]]
  tab <- data.frame(fit = PT$fit, term = PT$term, symbol = PT$symbol, PRIMARY_bal = PT$estimate, stringsAsFactors = FALSE)
  for (d in dirs) {
    f <- file.path(d, "hier_param_points.csv"); nm <- sub("^hierarchy_", "", basename(d))
    if (!file.exists(f)) { flag("no hier_param_points.csv in %s", d); next }
    x <- utils::read.csv(f, stringsAsFactors = FALSE); x <- x[x$component == "cond", ]
    tab[[nm]] <- vapply(seq_len(nrow(tab)), function(i) {
      v <- x$estimate[x$fit == tab$fit[i] & x$parameter == tab$term[i]]; if (length(v) == 1L) v else NA_real_ }, 0)
  }
  utils::write.csv(tab, file.path(OUT, "hier_param_points_bal_panels.csv"), row.names = FALSE)
  add(""); add("=== point estimates on every _bal panel (intervals exist for PRIMARY_bal only, by decision) ===")
  add("  wrote hier_param_points_bal_panels.csv: %d terms x %d panels", nrow(tab), ncol(tab) - 3L)
}
done()
cat("\nwrote hier_boot_param_points.csv and hier_boot_params_report.txt to", OUT, "\n")
