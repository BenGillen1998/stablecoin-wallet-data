#!/usr/bin/env Rscript
# RAW_PANEL EVENT_POINT OUT EXPECTED_EVENT_POINT_MD5
a <- commandArgs(TRUE); if (length(a) != 4L) stop("RAW_PANEL EVENT_POINT OUT EXPECTED_EVENT_POINT_MD5")
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))))
source(file.path(here, "numeric_lib.R")); numeric_load(here)
Sys.setenv(OMP_NUM_THREADS = "1", OPENBLAS_NUM_THREADS = "1", MKL_NUM_THREADS = "1")
stopifnot(grepl("^[a-f0-9]{32}$", a[4]),
  identical(unname(tools::md5sum(a[1])), "45efb2c76525f20abf0effaa396102c9"),
  identical(unname(tools::md5sum(a[2])), a[4]))
H <- readRDS(a[1]); P <- readRDS(a[2]); OUT <- a[3]
stopifnot(isTRUE(P$ok_event), identical(P$raw_panel_md5, "45efb2c76525f20abf0effaa396102c9"),
  identical(P$eps, 0), identical(H$M_S, H$M_S_raw), identical(P$events, EVENTS_FORMAL))
H$source_row <- seq_len(nrow(H))
fr <- tp_frames(H, P$keys, 0, P$centre, P$events, P$bases)
stopifnot(nrow(fr$all) == 49617L, nrow(fr$di) == 40676L,
  identical(as.numeric(fr$all$value), as.numeric(H$M_S_raw[H$H_S == 1L])),
  nrow(fr$d1) == sum(fr$all$value > 0), all(is.finite(fr$di$ly)))
files <- c("numeric_lib.R", "event_grid_point.R", paste0("vendor/", names(NUM_PINS)))
code <- setNames(unname(tools::md5sum(file.path(here, files))), files)
dest <- file.path(OUT, "event_grid_point.rds")
if (file.exists(dest)) {
  old <- readRDS(dest)
  stopifnot(isTRUE(old$ok), identical(old$code_md5, code), identical(old$event_point_md5, a[4]))
  cat("EVENT_GRID_ALREADY_COMPLETE\n"); quit(save = "no", status = 0)
}
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
write.csv(data.frame(name = c("raw_panel", "event_point"), path = a[1:2],
  md5 = unname(tools::md5sum(a[1:2]))), file.path(OUT, "input_manifest.csv"), row.names = FALSE)
writeLines(capture.output(sessionInfo()), file.path(OUT, "sessionInfo.txt"))
# The frozen Laplace predictions must be reproduced before changing the fit.
lap <- tp_quantities("LN", NULL, P$parts, fr, P$dF, P$groups)$contrasts
stopifnot(identical(lap$contrast_id, P$contrasts$contrast_id),
  max(abs(lap$mean_I_change_hat - P$contrasts$mean_I_change_hat)) < 1e-10)
grid_compile()
g0 <- numeric_endpoint(fr$all, "z0", P$parts$Z0, file.path(OUT, "Z0_diagnostics.rds"))
g1 <- numeric_endpoint(fr$d1, "z1", P$parts$Z1, file.path(OUT, "Z1_diagnostics.rds"))
parts <- list(Z0 = g0$snapshot, Z1 = g1$snapshot, INT = P$parts$INT)
grid <- tp_quantities("LN", NULL, parts, fr, P$dF, P$groups)$contrasts
stopifnot(identical(grid$contrast_id, lap$contrast_id))
# Full-mixture mean differences retain the paired total-flow coefficients and
# the original Gaussian interior; only the two endpoint likelihoods/modes change.
table <- data.frame(contrast_id = lap$contrast_id, event = lap$event, comparison = lap$contrast,
  laplace_pp = 100 * lap$mean_I_change_hat, fine_grid_pp = 100 * grid$mean_I_change_hat,
  difference_pp = 100 * (grid$mean_I_change_hat - lap$mean_I_change_hat),
  laplace_event_mean = lap$mean_I_event, fine_grid_event_mean = grid$mean_I_event,
  laplace_reference_mean = lap$mean_I_comparator, fine_grid_reference_mean = grid$mean_I_comparator)
# Independent response helper must agree with the accepted mean calculation.
ed <- fr$all[rowSums(fr$all$EV) > 0, ]
prediction_gate <- ne_compare_original_mean(ne_predictions(ed, parts, P$dF), grid)
x <- list(ok = TRUE, eps = 0, parts = parts, comparison = table, grid_contrasts = grid,
  laplace_contrasts = lap, endpoint_diagnostics = list(Z0 = g0, Z1 = g1),
  code_md5 = code, event_point_md5 = a[4], raw_panel_md5 = P$raw_panel_md5,
  maximum_absolute_change_pp = max(abs(table$difference_pp)), prediction_gate = prediction_gate)
numeric_save(x, dest)
write.csv(table, file.path(OUT, "event_integration_comparison.csv"), row.names = FALSE)
writeLines(c(sprintf("Maximum absolute change among twelve mean contrasts: %.10f percentage points", x$maximum_absolute_change_pp),
  "Point check only. No confidence intervals or coverage claim under fine-grid event fitting.",
  "The Gaussian interior, total-flow coefficients, observations, covariates and frozen spline design are unchanged.",
  "Endpoint conditional modes are recomputed at the fine-grid estimates."), file.path(OUT, "RESULT.txt"))
cat(sprintf("EVENT_GRID_COMPLETE max_change_pp=%.10f\n", x$maximum_absolute_change_pp))
