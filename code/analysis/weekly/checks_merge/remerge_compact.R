#!/usr/bin/env Rscript
# Re-summarize already validated compact exports locally; no raw panel/fits needed.
# Rscript remerge_compact.R VALIDATED_SUMMARY_DIR NEW_OUT
# Independently record NOEPS_COMPACT_MANIFEST_MD5 from the first merger's stdout.
a <- commandArgs(TRUE); if (length(a) != 2L) stop("Use VALIDATED_SUMMARY_DIR NEW_OUT")
HERE <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1]), winslash = "/"))
source(file.path(HERE, "merge_lib.R")); source(file.path(HERE, "production_lib.R"))
mp <- file.path(a[1], "compact_manifest.csv"); mh <- Sys.getenv("NOEPS_COMPACT_MANIFEST_MD5")
cm_assert(grepl("^[a-f0-9]{32}$", mh) && identical(unname(tools::md5sum(mp)), mh), "Compact manifest does not match independently recorded hash")
m <- cm_read_csv(mp)
cm_assert(!anyDuplicated(m$file) && all(basename(m$file) == m$file) && all(m$raw_panel_md5 == CM_RAW_HASH) && length(unique(m$kind)) == 1L, "Invalid compact manifest")
cm_assert(identical(unname(tools::md5sum(file.path(a[1], m$file))), m$md5), "Compact export changed or is incomplete")
read <- function(n) { cm_assert(n %in% m$file, paste("Missing compact file", n)); cm_read_csv(file.path(a[1], n)) }
RNGkind("Mersenne-Twister", "Inversion", "Rejection")
kind <- unique(m$kind)
if (kind == "cv") {
  cm_assert("COMPLETE" %in% m$file && identical(readLines(file.path(a[1], "COMPLETE")), "CV_MERGE_COMPLETE"), "Unvalidated CV compact export")
  rows <- read("validated_cv_rows.csv"); periods <- read("validated_cv_periods.csv")
  cm_assert(all(vapply(split(rows$rid, rows$scheme), function(v) length(v) == 49617L && !anyDuplicated(v), TRUE)), "Incomplete compact CV weeks")
  ans <- cm_score_cv(rows, periods); reference <- read("cv_scores.csv")
  z <- cm_compare(ans$scores, reference, c("scheme", "score"), c("three_part_per_week", "ordered_beta_per_week", "tp_minus_ob_per_week", "pct_lo", "pct_hi"))
  cm_assert(max(abs(as.matrix(z[grepl("_change$", names(z))]))) < 1e-11, "Compact CV summary does not reproduce validated output")
} else {
  cm_assert(kind == "ob" && "COMPLETE" %in% m$file && identical(readLines(file.path(a[1], "COMPLETE")), "OB_MERGE_COMPLETE"), "Unvalidated OB compact export")
  lib <- file.path(HERE, "../baseline/vendor/tp_lib.R")
  cm_assert(identical(unname(tools::md5sum(lib)), "e99f930802a36838c1f81ac05f90f2f0"), "Original inference library changed"); source(lib)
  pt <- read("ob_standardized_point.csv"); st <- read("ob_standardized_draws.csv"); cd <- read("ob_conditional_draws.csv")
  ca <- read("ob_conditional_calibration.csv"); sr <- read("source_draw_manifest.csv")
  cm_assert(nrow(st) == 3000L && nrow(cd) == 500L && nrow(sr) == 500L && identical(as.integer(cd$rep_id), TP_IDS) && identical(as.integer(sr$rep_id), TP_IDS), "Incomplete or reordered compact OB draws")
  cm_assert(identical(as.integer(cd$seed), 20260915L + TP_IDS) && identical(as.integer(sr$seed), 20260915L + TP_IDS), "Wrong compact OB seeds")
  cm_assert(identical(as.integer(st$rep_id), rep(TP_IDS, each = 6L)) && identical(as.integer(st$seed), rep(20260915L + TP_IDS, each = 6L)), "Wrong standardized draw IDs/seeds")
  rr <- lapply(seq_along(TP_IDS), function(j) {
    v <- st[st$rep_id == TP_IDS[j], c("category", CM_STD)]; cm_assert(identical(v$category, pt$category), "Compact OB group mismatch")
    list(std_ob = v, conditional = setNames(as.numeric(unlist(cd[j, CM_COND], use.names = FALSE)), CM_COND))
  })
  ca <- ca[match(CM_COND, ca$quantity), ]; cm_assert(!anyNA(ca$quantity), "Missing point calibration")
  ans <- cm_ob_summary(pt, rr, setNames(ca$fitted, CM_COND), setNames(ca$observed, CM_COND), as.matrix(sr[CM_COND]), tp_sup_t)
  z <- cm_compare(ans$contrasts, read("ob_category_contrasts.csv"), c("model", "quantity", "category"), c("estimate", "boot_sd", "pct_lo", "pct_hi"))
  cm_assert(max(abs(as.matrix(z[grepl("_change$", names(z))]))) < 1e-11, "Compact OB summary does not reproduce validated output")
}
cm_assert(!dir.exists(a[2]) || !length(list.files(a[2], all.files = TRUE, no.. = TRUE)), "Output must be new/empty")
dir.create(a[2], recursive = TRUE, showWarnings = FALSE)
saveRDS(ans, file.path(a[2], paste0(kind, "_summary.rds")))
if (kind == "cv") {
  write.csv(ans$scores, file.path(a[2], "cv_scores.csv"), row.names = FALSE); write.csv(ans$folds, file.path(a[2], "cv_fold_scores.csv"), row.names = FALSE)
} else {
  write.csv(ans$contrasts, file.path(a[2], "ob_category_contrasts.csv"), row.names = FALSE)
  write.csv(ans$absolute, file.path(a[2], "ob_standardized_absolute.csv"), row.names = FALSE)
  write.csv(ans$calibration, file.path(a[2], "ob_conditional_calibration.csv"), row.names = FALSE)
}
cm_record(a[2], HERE, c(mp, file.path(a[1], m$file)))
writeLines(paste("COMPLETE: reproduced validated", kind, "summary from compact exports"), file.path(a[2], "COMPLETE"))
cat("COMPACT_REMERGE_COMPLETE\n")
