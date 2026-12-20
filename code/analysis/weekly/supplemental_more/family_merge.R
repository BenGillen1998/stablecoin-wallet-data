#!/usr/bin/env Rscript
a <- commandArgs(TRUE); if (length(a) != 1L) stop("FAMILY_OUT required")
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))))
source(file.path(here, "sm_common.R")); OUT <- a[1]; pins <- sm_pins("family_worker.R")
P <- readRDS(file.path(OUT, "point.rds")); stopifnot(isTRUE(P$ok), identical(P$code_md5, pins), identical(P$raw_md5, SM_RAW_MD5))
F <- c("OB", "LN", "B1", "G1"); Q <- c("lt", "E")
draw <- array(NA_real_, c(500L, 4L, 2L), dimnames = list(as.character(TP_IDS), F, Q))
obs <- matrix(NA_real_, 500L, 2L, dimnames = list(NULL, Q))
for (j in seq_along(TP_IDS)) {
  r <- TP_IDS[j]; x <- readRDS(file.path(OUT, "reps", sprintf("rep_%05d.rds", r)))
  stopifnot(isTRUE(x$ok), identical(x$rep_id, r), identical(x$seed, 20260915L + r),
            identical(x$code_md5, pins), identical(x$raw_md5, SM_RAW_MD5))
  draw[j, , ] <- as.matrix(x$summary[match(F, x$summary$family), Q]); obs[j, ] <- x$observed[Q]
}
stopifnot(all(is.finite(draw)), all(is.finite(obs)))
pt <- as.matrix(P$summary[match(F, P$summary$family), Q]); rownames(pt) <- F
alts <- c("LN", "B1", "G1")
M <- do.call(rbind, lapply(Q, function(q) t(vapply(alts, function(f) draw[, f, q] - draw[, "OB", q], numeric(500)))))
hat <- unlist(lapply(Q, function(q) vapply(alts, function(f) pt[f, q] - pt["OB", q], 0)))
band <- tp_sup_t(M, hat, "p4d:family_6")
dec <- function(lo, hi, m) if (lo > -m && hi < m) "equivalent" else if (lo > m || hi < -m) "change beyond margin" else "inconclusive"
out <- data.frame(quantity = rep(Q, each = 3), alternative = rep(alts, 2), baseline = "OB",
  diff_pp = 100 * hat, supt_lo_pp = 100 * band$lo, supt_hi_pp = 100 * band$hi,
  required_margin_pp = 100 * pmax(abs(band$lo), abs(band$hi)), c6 = band$c, c6_mcse = band$mcse, n_draws = 500L)
out$decision_2pp <- mapply(dec, out$supt_lo_pp, out$supt_hi_pp, 2)
write.csv(out, file.path(OUT, "family_response_audit.csv"), row.names = FALSE)
# Existing calibration gaps, pointwise paired fitted-minus-observed intervals.
gaps <- do.call(rbind, lapply(F, function(f) do.call(rbind, lapply(Q, function(q) {
  ci <- quantile(draw[, f, q] - obs[, q], c(.025, .975), type = 7, names = FALSE)
  data.frame(family = f, quantity = q, fitted_pct = 100 * pt[f, q], observed_pct = 100 * P$observed[q],
    gap_pp = 100 * (pt[f, q] - P$observed[q]), lower_pp = 100 * ci[1], upper_pp = 100 * ci[2], n = 500L)
}))))
write.csv(gaps, file.path(OUT, "family_calibration_gaps.csv"), row.names = FALSE)
saveRDS(list(point = pt, draws = draw, observed = obs, ids = TP_IDS, band = band), file.path(OUT, "family_agreement_draws.rds"))
writeLines(c("All 500 prescribed paired samples accepted; no replacement or failure deletion.",
  "Six-contrast sup-t family: LN/B1/G1 minus OB for pooled balanced probability and mean imbalance.",
  "All non-Gaussian components use Laplace fitting; predictions use conditional modes.",
  "Existing exploratory two-percentage-point equivalence margin retained."), file.path(OUT, "INFERENCE.txt"))
cat("FAMILY_MERGE_COMPLETE\n")
