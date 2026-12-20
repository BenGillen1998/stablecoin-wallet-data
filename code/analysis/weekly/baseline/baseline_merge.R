#!/usr/bin/env Rscript
# Strict merge: every one of the 500 prescribed sample IDs must be accepted.
args <- commandArgs(TRUE)
script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
HERE <- dirname(normalizePath(script, mustWork = TRUE))
source(file.path(HERE, "baseline_lib.R")); baseline_load_libraries(HERE)
baseline_assert(length(args) == 2L, "Usage: baseline_merge.R MANIFEST OUT")
MANIFEST <- args[1]; OUT <- args[2]
provenance <- baseline_provenance(HERE, MANIFEST)
pt <- readRDS(file.path(OUT, "point.rds"))
baseline_assert(isTRUE(pt$ok) && identical(pt$provenance, provenance), "Point provenance/acceptance mismatch")
files <- file.path(OUT, "reps", sprintf("rep_%05d.rds", TP_IDS))
baseline_assert(all(file.exists(files)), paste("Missing prescribed draws:", paste(TP_IDS[!file.exists(files)], collapse = ",")))
reps <- lapply(files, readRDS)
for (j in seq_along(reps)) {
  x <- reps[[j]]; id <- TP_IDS[j]
  baseline_assert(isTRUE(x$ok) && identical(x$provenance, provenance) && x$rep_id == id && x$seed == BASELINE_SEED + id,
                  paste("Unaccepted/stale/mismatched draw", id))
  baseline_assert(!is.null(x$certified_sample) && x$certified_sample$rep_id == id &&
                    file.exists(x$certified_sample$path) &&
                    unname(tools::md5sum(x$certified_sample$path)) == x$certified_sample$md5,
                  paste("Certified sampling input changed", id))
}
dest <- file.path(OUT, "merged"); dir.create(dest, recursive = TRUE, showWarnings = FALSE)
writecsv <- function(x, name) write.csv(x, file.path(dest, paste0(name, ".csv")), row.names = FALSE)
writecsv(pt$std_exact, "standardized_point")
writecsv(do.call(rbind, lapply(reps, function(x) cbind(rep_id = x$rep_id, x$std_exact))), "standardized_draws")
writecsv(pt$shares, "calibration_point")
writecsv(do.call(rbind, lapply(reps, function(x) cbind(rep_id = x$rep_id, x$shares))), "calibration_draws")
writecsv(pt$parameters, "parameters_point")
writecsv(do.call(rbind, lapply(reps, function(x) cbind(rep_id = x$rep_id, x$parameters))), "parameter_draws")
writecsv(do.call(rbind, lapply(reps, function(x) cbind(rep_id = x$rep_id, x$counts))), "outcome_counts_draws")
writecsv(data.frame(rep_id = TP_IDS, seed = BASELINE_SEED + TP_IDS,
                   certified_sample_md5 = vapply(reps, function(x) x$certified_sample$md5, ""),
                   sample_rows = vapply(reps, function(x) length(x$sample_rows), 1L),
                   seconds = vapply(reps, function(x) x$seconds, 0),
                   Z0_max_gradient = vapply(reps, function(x) x$diagnostics$Z0$max_abs_grad, 0),
                   Z1_max_gradient = vapply(reps, function(x) x$diagnostics$Z1$max_abs_grad, 0),
                   Z0_restart_gain = vapply(reps, function(x) x$diagnostics$Z0$restart_gain, 0),
                   Z1_restart_gain = vapply(reps, function(x) x$diagnostics$Z1$restart_gain, 0)), "fit_status")
percentile <- function(point, draws) {
  baseline_assert(all(is.finite(point)) && all(is.finite(draws)), "Non-finite bootstrap quantity")
  q <- t(apply(draws, 1L, quantile, probs = c(.025, .975), names = FALSE, type = 7))
  data.frame(estimate = unname(point), lower = q[, 1], upper = q[, 2])
}
keys <- paste(pt$parameters$part, pt$parameters$term, sep = "::")
M <- vapply(reps, function(x) {
  k <- paste(x$parameters$part, x$parameters$term, sep = "::")
  baseline_assert(identical(k, keys), "Bootstrap parameter design changed")
  x$parameters$estimate
}, numeric(length(keys)))
writecsv(cbind(pt$parameters[c("part", "term")], percentile(pt$parameters$estimate, M)), "parameter_intervals")
std_ci <- do.call(rbind, lapply(names(pt$std_exact)[-1], function(metric) {
  M <- vapply(reps, function(x) x$std_exact[[metric]][match(pt$std_exact$category, x$std_exact$category)], numeric(nrow(pt$std_exact)))
  cbind(category = pt$std_exact$category, metric = metric, percentile(pt$std_exact[[metric]], M))
}))
writecsv(std_ci, "standardized_pointwise_intervals")
cal_metrics <- c("I0", "I_lt_0.02", "I_lt_0.1", "I1", "mean_I", "interior_lt_0.1", "interior_lt_0.02")
cal_ci <- do.call(rbind, lapply(cal_metrics, function(metric) {
  M <- vapply(reps, function(x) x$shares[[metric]][match(pt$shares$category, x$shares$category)], numeric(nrow(pt$shares)))
  cbind(category = pt$shares$category, metric = metric, percentile(pt$shares[[metric]], M))
}))
writecsv(cal_ci, "calibration_pointwise_intervals")
family <- list()
for (ref in c("Unidentified", "Bridge")) {
  hat <- baseline_contrasts(pt$std_exact, ref)
  M <- vapply(reps, function(x) baseline_contrasts(x$std_exact, ref), numeric(length(hat)))
  z <- tp_sup_t(M, hat, paste("noepsilon-category", ref), alpha = .05)
  family[[ref]] <- z
  writecsv(data.frame(contrast = names(hat), reference = ref, estimate = unname(hat),
                     lower = unname(z$lo), upper = unname(z$hi), standard_error = unname(z$sd),
                     simultaneous_critical = z$c, n_draws = length(TP_IDS)),
           paste0("category_contrasts_", tolower(ref)))
}
# Retain complete snapshots AND source-row sample identities so other analyses
# can verify pairing before combining unchanged flow/holding-time coefficient draws.
baseline_atomic(list(point = pt, reps = reps, provenance = provenance, families = family), file.path(dest, "baseline_bundle.rds"))
writeLines(c("All 500 prescribed draws accepted; no replacements or omissions.",
             "Separate 95% sup-t families each cover five mean-I and five balanced-probability contrasts.",
             "Bridge and unidentified families do not have joint coverage with one another.",
             "No across-model equivalence test is supplied by this merge.",
             "Standardized shares integrate observation-period random intercepts; calibration uses their conditional modes.",
             "Bootstrap standardization averages over the resampled active observations."), file.path(dest, "inference_notes.txt"))
writeLines(capture.output(sessionInfo()), file.path(dest, "sessionInfo.txt"))
writeLines("COMPLETE: 500 accepted no-epsilon baseline imbalance draws", file.path(dest, "COMPLETE"))
cat("MERGE_COMPLETE\n")
