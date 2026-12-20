#!/usr/bin/env Rscript
# Rscript ob_merge.R OB_ROOT FAMILY_POINT_RDS DIRECT_REPS_OR_PINNED_MANIFEST_CSV OUT
a <- commandArgs(TRUE); if (length(a) != 4L) stop("Use OB_ROOT FAMILY_POINT_RDS DIRECT_REPS_OR_PINNED_MANIFEST_CSV OUT")
HERE <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1]), winslash = "/"))
source(file.path(HERE, "merge_lib.R")); source(file.path(HERE, "production_lib.R")); source(file.path(HERE, "source_lib.R"))
RNGkind("Mersenne-Twister", "Inversion", "Rejection")
raw <- cm_load(HERE); d <- raw$d; P <- raw$P
if (dir.exists(a[3])) {
  src <- cm_source_manifest(a[3], raw$H, TP_IDS)
  source_files <- file.path(a[3], sprintf("rep_%05d.rds", TP_IDS))
} else {
  hash <- Sys.getenv("NOEPS_SOURCE_MANIFEST_MD5")
  cm_assert(grepl("^[a-f0-9]{32}$", hash), "A downloaded source manifest requires its independently recorded NOEPS_SOURCE_MANIFEST_MD5")
  pin(a[3], hash); src <- cm_read_csv(a[3]); source_files <- a[3]
}
cm_validate_source_manifest(src, TP_IDS)
point <- readRDS(a[2]); cm_same(point$input_md5, CM_RAW_HASH, "Family point response")
for (k in c("keys", "eps", "centre", "bases", "events")) cm_assert(identical(point$metadata[[k]], P[[k]]), paste("Family point metadata", k))
pp <- file.path(dirname(a[2]), "provenance.csv"); cm_assert(file.exists(pp), "Missing family point provenance")
pr <- cm_read_csv(pp)
cm_family_provenance(pr)
s <- point$models$OB; cm_health(s, "OB full-sample point")
pt <- ob_std(d, s, ob_marg(s))
cm_assert(identical(as.character(pt$category), T5_GROUPS), "Wrong OB point groups")
fine <- point$standardized[point$standardized$model == "OB", ]
grid_gap <- max(abs(pt$lt_marg - fine$probability[match(pt$category, fine$category)]))
cm_assert(is.finite(grid_gap) && grid_gap < 1e-5, "Original bootstrap standardization grid differs materially from fine-grid point summary")
e <- tp_eta(s, tp_design(d, FALSE), d$wallet_episode)
pc <- c(mean_I = mean(ob_mean(e, s$psi, s$phi)), balanced = mean(ob_lt(e, s$psi, s$phi)), offsetting = mean(plogis(e - s$psi[1], lower.tail = FALSE)), one_sided = mean(plogis(e - s$psi[2])))
ca <- point$calibration[point$calibration$model == "OB" & point$calibration$category == "All", ]
cm_assert(nrow(ca) == 1L && max(abs(pc - unlist(ca[c("mean_I", "I_lt_0.1", "I0", "I1")], use.names = FALSE))) < 1e-10, "OB point calibration differs from family export")
files <- file.path(a[1], "reps", sprintf("rep_%05d.rds", TP_IDS))
cm_assert(length(files) == 500L && all(file.exists(files)), paste("Need all 500 OB draws; found", sum(file.exists(files))))
reps <- vector("list", 500L)
for (j in seq_along(TP_IDS)) {
  x <- readRDS(files[j]); cm_validate_ob(x, TP_IDS[j], cm_worker_hashes("ob"), CM_RAW_HASH, src$source_rows_md5[j], src$n_active[j], T5_GROUPS)
  reps[[j]] <- x
}
ans <- cm_ob_summary(pt, reps, pc, cm_observed(d$value), as.matrix(src[CM_COND]), tp_sup_t)
old <- cm_read_reference(HERE, "t05_category_contrasts_std.csv"); old <- old[old$model == "ob", ]
comp <- cm_compare(ans$contrasts, old, c("model", "quantity", "category"), c("estimate", "boot_sd", "pct_lo", "pct_hi"))
bands <- cm_compare(ans$contrasts[ans$contrasts$quantity %in% c("E_marg", "lt_marg"), ], old, c("model", "quantity", "category"), c("supt_lo", "supt_hi"))
oldca <- cm_read_reference(HERE, "t05_calibration_cells.csv"); oldca <- oldca[oldca$cell == "All" & oldca$rule == "mode", ]
qmap <- c(E = "mean_I", lt = "balanced", P0 = "offsetting", P1 = "one_sided")
oldca$quantity <- unname(qmap[oldca$quantity]); oldca$fitted <- oldca$ordered_beta; oldca$gap <- oldca$gap_ob; oldca$gap_lo <- oldca$gap_ob_lo; oldca$gap_hi <- oldca$gap_ob_hi
compca <- cm_compare(ans$calibration, oldca, "quantity", c("observed", "fitted", "gap", "gap_lo", "gap_hi"))
new_out(a[4])
write.csv(ans$absolute, file.path(a[4], "ob_standardized_absolute.csv"), row.names = FALSE)
write.csv(ans$contrasts, file.path(a[4], "ob_category_contrasts.csv"), row.names = FALSE)
write.csv(ans$calibration, file.path(a[4], "ob_conditional_calibration.csv"), row.names = FALSE)
write.csv(fine, file.path(a[4], "ob_standardized_point_fine.csv"), row.names = FALSE)
write.csv(comp, file.path(a[4], "ob_contrasts_old_new.csv"), row.names = FALSE)
write.csv(bands, file.path(a[4], "ob_bands_old_new.csv"), row.names = FALSE)
write.csv(compca, file.path(a[4], "ob_calibration_old_new.csv"), row.names = FALSE)
write.csv(src, file.path(a[4], "source_draw_manifest.csv"), row.names = FALSE)
draws <- do.call(rbind, lapply(seq_along(reps), function(j) cbind(rep_id = TP_IDS[j], seed = 20260915L + TP_IDS[j], reps[[j]]$std_ob)))
write.csv(draws, file.path(a[4], "ob_standardized_draws.csv"), row.names = FALSE)
cd <- data.frame(rep_id = TP_IDS, seed = 20260915L + TP_IDS, do.call(rbind, lapply(reps, `[[`, "conditional")))
write.csv(cd, file.path(a[4], "ob_conditional_draws.csv"), row.names = FALSE)
write.csv(pt, file.path(a[4], "ob_standardized_point.csv"), row.names = FALSE)
diag <- do.call(rbind, lapply(reps, function(x) data.frame(rep_id = x$rep_id, seed = x$seed, n_active = x$n_active, max_grad = x$ob$health$max_grad,
  re_sd = x$ob$re_sd, logLik = x$ob$logLik, eta_gap = x$eta_gap, attempts = length(x$attempts), seconds = x$seconds)))
write.csv(diag, file.path(a[4], "ob_fit_checks.csv"), row.names = FALSE)
saveRDS(c(ans, list(rep_ids = TP_IDS, input_md5 = CM_RAW_HASH, draw_md5 = tools::md5sum(files), point_md5 = unname(tools::md5sum(a[2])), grid_gap = grid_gap)), file.path(a[4], "ob_summary.rds"))
cm_record(a[4], HERE, c(raw$paths, files, a[2], pp, source_files, file.path(HERE, "reference", c("t05_category_contrasts_std.csv", "t05_calibration_cells.csv", "manifest.csv"))))
writeLines(c("Complete: all 500 original retained IDs and seeds, accepted fits, raw-input/code/source hashes verified; no draws omitted or replaced.",
  "Standardized predictions average each assigned category over the draw's active observations and integrate observation-period random intercepts.",
  "The original 95% sup-t family contains 10 contrasts: five categories versus Unidentified for mean imbalance and balanced probability. This is the OB family alone.",
  "Absolute category intervals and conditional calibration intervals are pointwise percentile intervals; they are not the ten-contrast band.",
  "Conditional calibration uses the fitted period modes and actual categories. It is not the standardized All row; no new All confidence interval is constructed.",
  sprintf("Original standardization grid versus the denser point grid maximum probability difference: %.12g.", grid_gap),
  "Old/new output changes are descriptive, not a new equivalence or significance test."), file.path(a[4], "README.txt"))
writeLines("OB_MERGE_COMPLETE", file.path(a[4], "COMPLETE"))
cm_compact_manifest(a[4], c("ob_standardized_point.csv", "ob_standardized_draws.csv", "ob_conditional_draws.csv", "ob_conditional_calibration.csv",
                          "source_draw_manifest.csv", "ob_category_contrasts.csv", "COMPLETE"), "ob")
cat("OB_MERGE_COMPLETE\n")
