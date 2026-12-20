#!/usr/bin/env Rscript
# Rscript checks_merge/cv_merge.R CV_ROOT OUT
a <- commandArgs(TRUE); if (length(a) != 2L) stop("Use CV_ROOT OUT")
HERE <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1]), winslash = "/"))
source(file.path(HERE, "merge_lib.R")); source(file.path(HERE, "production_lib.R"))
RNGkind("Mersenne-Twister", "Inversion", "Rejection")
raw <- cm_load(HERE); d <- raw$d; d$base <- raw$H$base[match(d$source_row, raw$H$source_row)]
input_hashes <- setNames(c(CM_RAW_HASH, CM_META_HASH), c(CM_REMOTE_RAW, CM_REMOTE_META))
expected <- lapply(setNames(c("wallet", "block"), c("wallet", "block")), function(s) cm_expected_folds(d, s))
files <- character(); assignment_files <- character(); bundles <- list()
for (sch in c("wallet", "block")) for (f in 1:5) {
  folder <- file.path(a[1], paste0(sch, "_", f)); p <- file.path(folder, sprintf("cv_%s_%d.rds", sch, f)); af <- file.path(folder, "fold_assignments.csv")
  cm_assert(file.exists(p) && file.exists(af), paste("Missing required CV fold:", sch, f))
  x <- readRDS(p); ass <- cm_read_csv(af)
  cm_validate_cv(x, ass, expected[[sch]], d, sch, f, cm_worker_hashes("cv"), input_hashes)
  bundles[[length(bundles) + 1L]] <- x; files <- c(files, p); assignment_files <- c(assignment_files, af)
}
rows <- do.call(rbind, lapply(bundles, `[[`, "rows"))
periods <- do.call(rbind, lapply(bundles, function(x) cbind(scheme = x$scheme, fold = x$fold, x$periods)))
for (s in c("wallet", "block")) cm_assert(setequal(rows$rid[rows$scheme == s], d$source_row) && sum(rows$scheme == s) == nrow(d), "Not all raw active observations are held out exactly once")
ans <- cm_score_cv(rows, periods)
old <- cm_read_reference(HERE, "t05_cv_scores.csv")
comparison <- cm_compare(ans$scores, old, c("scheme", "score"), c("three_part_per_week", "ordered_beta_per_week", "tp_minus_ob_per_week", "pct_lo", "pct_hi"))
new_out(a[2])
write.csv(ans$scores, file.path(a[2], "cv_scores.csv"), row.names = FALSE)
write.csv(ans$folds, file.path(a[2], "cv_fold_scores.csv"), row.names = FALSE)
write.csv(data.frame(draw = seq_len(2000L), ans$draws, check.names = FALSE), file.path(a[2], "cv_score_difference_draws.csv"), row.names = FALSE)
write.csv(comparison, file.path(a[2], "cv_old_new.csv"), row.names = FALSE)
write.csv(do.call(rbind, lapply(bundles, function(x) cbind(scheme = x$scheme, fold = x$fold, x$diag))), file.path(a[2], "cv_fit_checks.csv"), row.names = FALSE)
# Compact inputs allow exact local re-summarization without the fitted snapshots.
write.csv(rows, file.path(a[2], "validated_cv_rows.csv"), row.names = FALSE)
write.csv(periods, file.path(a[2], "validated_cv_periods.csv"), row.names = FALSE)
saveRDS(list(scores = ans$scores, folds = ans$folds, difference_draws = ans$draws, input_md5 = input_hashes,
             fold_md5 = tools::md5sum(files), seed = T5_SEED, n_draws = 2000L), file.path(a[2], "cv_summary.rds"))
cm_record(a[2], HERE, c(raw$paths, files, assignment_files, file.path(HERE, "reference", c("t05_cv_scores.csv", "manifest.csv"))))
writeLines(c("Complete: ten folds, all eligible weeks exactly once in each scheme, all fits accepted.",
  "Primary log score sums joint held-out log predictive densities within observation period and divides by held-out weeks.",
  "Intervals: paired difference LN minus OB, 2000 whole-wallet resamples within category, seed 20261106 once for wallet then block; type-7 percentile 95% limits.",
  "Folds and fitted models are held fixed. The full-panel spline bases/centering are retained. These are internal predictive checks.",
  "Old/new changes are descriptive: removing recoding changes the response, endpoint masses, and which measure branch supplies each log score. They are not paired tests across response definitions.",
  "The original CV logit safety bounds change zero raw observations."), file.path(a[2], "README.txt"))
writeLines("CV_MERGE_COMPLETE", file.path(a[2], "COMPLETE"))
cm_compact_manifest(a[2], c("validated_cv_rows.csv", "validated_cv_periods.csv", "cv_scores.csv", "COMPLETE"), "cv")
cat("CV_MERGE_COMPLETE\n")
