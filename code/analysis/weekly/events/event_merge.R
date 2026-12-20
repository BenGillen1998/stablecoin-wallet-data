#!/usr/bin/env Rscript
# OUT. This merge requires all 5,000 prescribed draws; it never drops failures.
args <- commandArgs(TRUE)
if (length(args) != 1L) stop("OUT required")
this <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))))
source(file.path(this, "event_common.R"))
OUT <- args[1]; P <- readRDS(file.path(OUT, "point_LN.rds"))
stopifnot(isTRUE(P$ok_event), identical(P$code_md5, ne_code_pins()), identical(P$eps, 0))
pred <- vector("list", 5000L); flow <- vector("list", 5000L); coef <- list(); status <- vector("list", 5000L)
coef_vector <- function(x) {
  events <- as.character(P$events$id)
  c(setNames(vapply(events, function(e) ne_coef(x$dF, e), 0), paste0("flow::", events)),
    unlist(lapply(c("Z0", "Z1", "INT"), function(part)
      setNames(vapply(events, function(e) ne_coef(x$parts[[part]]$cond, paste0("EV", e)), 0),
               paste0(part, "::", events))), use.names = TRUE))
}
for (r in seq_len(5000L)) {
  path <- file.path(OUT, "reps", sprintf("rep_%05d.rds", r))
  x <- if (file.exists(path)) readRDS(path) else NULL
  good <- !is.null(x) && isTRUE(x$ok_event) && identical(x$rep_id, r) &&
    identical(x$seed, 20260915L + r) && identical(x$code_md5, P$code_md5) &&
    identical(x$raw_panel_md5, P$raw_panel_md5) && isTRUE(x$source_row_gate)
  status[[r]] <- data.frame(rep_id = r, ok = good,
    seconds = if (is.null(x$wall_seconds)) NA_real_ else x$wall_seconds,
    message = if (is.null(x)) "missing" else if (is.null(x$error)) "" else x$error)
  if (good) {
    stopifnot(nrow(x$predictions) == 24L, all(x$predictions$rep_id == r))
    pred[[r]] <- x$predictions
    flow[[r]] <- data.frame(rep_id = r, seed = x$seed, event = names(x$dF), delta_F = unname(x$dF))
    if (r %in% TP_IDS) coef[[as.character(r)]] <- coef_vector(x)
  }
}
status <- do.call(rbind, status)
write.csv(status, file.path(OUT, "draw_status.csv"), row.names = FALSE)
if (!all(status$ok)) stop("Incomplete prescribed ensemble: see draw_status.csv; no inferential results emitted")
D <- do.call(rbind, pred); F <- do.call(rbind, flow); Q <- P$predictions
stopifnot(nrow(D) == 120000L, !anyDuplicated(D[c("rep_id", "event", "comparison", "quantity")]),
          nrow(F) == 30000L, !anyDuplicated(F[c("rep_id", "event")]))
write.csv(Q, file.path(OUT, "point.csv"), row.names = FALSE)
write.csv(D, file.path(OUT, "draws.csv"), row.names = FALSE)
write.csv(data.frame(event = names(P$dF), delta_F = unname(P$dF)), file.path(OUT, "flow_point.csv"), row.names = FALSE)
write.csv(F, file.path(OUT, "flow_draws.csv"), row.names = FALSE)
summary <- lapply(seq_len(nrow(Q)), function(i) {
  q <- Q[i, ]; z <- D$change[D$quantity == q$quantity & D$event == q$event & D$comparison == q$comparison]
  stopifnot(length(z) == 5000L, all(is.finite(z)))
  # Each quantity has its own 12-contrast family, as explicitly labeled below.
  ci <- quantile(z, c(.025, .975, .025 / 12, 1 - .025 / 12), type = 7, names = FALSE)
  data.frame(q, pointwise_lower = ci[1], pointwise_upper = ci[2],
    simultaneous_lower = ci[3], simultaneous_upper = ci[4], bootstrap_sd = sd(z),
    family = paste0(q$quantity, ": six events x two comparisons"), family_n = 12L,
    coverage = .95, n_boot = 5000L, units = "probability units; multiply by 100 for percentage points")
})
write.csv(do.call(rbind, summary), file.path(OUT, "response_intervals.csv"), row.names = FALSE)
# Preserve the existing 500 prescribed coefficient IDs; direction is absent.
M <- do.call(cbind, coef[as.character(TP_IDS)]); hat <- coef_vector(P)
stopifnot(ncol(M) == 500L, nrow(M) == 24L, identical(rownames(M), names(hat)))
band <- tp_sup_t(M, hat, "no_epsilon_event_24_coefficients_20261123")
write.csv(data.frame(coefficient = names(hat), estimate = unname(hat),
  lower = band$lo, upper = band$hi, bootstrap_sd = band$sd, critical_value = band$c,
  family_n = 24L, n_boot = 500L), file.path(OUT, "event_coefficient_intervals.csv"), row.names = FALSE)
saveRDS(list(ids = TP_IDS, estimates = hat, draws = M, band = band), file.path(OUT, "event_coefficients_500.rds"))
writeLines(capture.output(sessionInfo()), file.path(OUT, "merge_sessionInfo.txt"))
cat("MERGE_PASS 5000/5000; mean imbalance and balanced probability have separate 12-contrast families\n")
