#!/usr/bin/env Rscript
# PANEL BASELINE_PANEL FROZEN_POINT OUT RAW_PANEL_MD5
args <- commandArgs(TRUE)
if (length(args) != 5L) stop("PANEL BASELINE_PANEL FROZEN_POINT OUT RAW_PANEL_MD5 required")
this <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))))
source(file.path(this, "event_common.R"))
C <- ne_load(args[1], args[2], args[3], args[4], args[5])
OUT <- args[4]; path <- file.path(OUT, "point_LN.rds")
if (file.exists(path)) stop("Point output exists; use a new output directory for a new point fit")
write.csv(C$provenance, file.path(OUT, "input_manifest.csv"), row.names = FALSE)
write.csv(data.frame(file = names(C$code_md5), md5 = unname(C$code_md5)),
          file.path(OUT, "code_manifest.csv"), row.names = FALSE)
writeLines(capture.output(sessionInfo()), file.path(OUT, "point_sessionInfo.txt"))
# Reconstruct the certified comparison independently before fitting the change.
B <- readRDS(args[2]); B$source_row <- seq_len(nrow(B))
bf <- tp_frames(B, C$P$keys, C$P$eps, C$P$centre, C$P$events, C$P$bases)
bp <- ne_predictions(bf$all[rowSums(bf$all$EV) > 0, ], C$P$event[c("Z0", "Z1", "INT")], C$P$dF)
original_gate <- ne_compare_original_mean(bp, C$P$contrasts)
rm(B, bf, bp); invisible(gc(FALSE))
z <- ne_fit(C$fr, C$P, C$P$dF, 0L, NA_integer_, check_all_rows = TRUE)
z$family <- "LN"; z$event <- z$parts
z$bases <- C$P$bases; z$events <- C$P$events; z$centre <- C$P$centre
z$keys <- C$P$keys; z$groups <- C$P$groups; z$code_md5 <- C$code_md5
z$raw_panel_md5 <- C$raw_panel_md5; z$provenance <- C$provenance
z$original_prediction_gate <- original_gate; z$session <- capture.output(sessionInfo())
z$response_counts <- c(active = nrow(C$fr$all), zero = sum(C$fr$all$value == 0),
  one = sum(C$fr$all$value == 1), interior = nrow(C$fr$di),
  interior_at_most_old_epsilon = sum(C$fr$di$value <= 1e-6))
if (z$ok_event) {
  # Independent adaptive quadrature checks the fixed accepted 161-node grid.
  # Deterministic spread of event predictors, preserving bootstrap seed rules.
  ed <- C$fr$all[rowSums(C$fr$all$EV) > 0, ]
  eta <- tp_eta(z$parts$INT, tp_design(ed, TRUE), ed$wallet_episode)
  sg <- tp_disp(z$parts$INT, TP_SPEC$LN, ed)
  ii <- unique(round(seq(1, length(eta), length.out = min(300L, length(eta)))))
  exact <- vapply(ii, function(i) integrate(function(x) plogis(eta[i] + sg[i] * x) * dnorm(x),
    -Inf, Inf, rel.tol = 1e-11)$value, 0)
  z$quadrature_gap <- max(abs(exact - ln_mean(eta[ii], sg[ii])))
  if (!is.finite(z$quadrature_gap) || z$quadrature_gap > 1e-9) {
    z$ok_event <- FALSE; z$error <- "Accepted mean grid fails adaptive-quadrature check"
  }
}
ne_save(z, path)
write.csv(data.frame(quantity = names(z$response_counts), count = unname(z$response_counts)),
          file.path(OUT, "response_counts.csv"), row.names = FALSE)
if (!isTRUE(z$ok_event)) stop("Event point fit failed: saved diagnostics; no bootstrap may proceed")
write.csv(z$predictions, file.path(OUT, "point_predictions.csv"), row.names = FALSE)
write.csv(z$contrasts, file.path(OUT, "point_mean_contrasts.csv"), row.names = FALSE)
cat(sprintf("POINT_PASS seconds=%.1f mean_grid_gap=%.3g exact_zero=%d interior=%d\n",
            z$seconds, z$quadrature_gap, z$response_counts[["zero"]], z$response_counts[["interior"]]))
