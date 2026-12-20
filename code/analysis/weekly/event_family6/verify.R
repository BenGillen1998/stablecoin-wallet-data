#!/usr/bin/env Rscript
# Independent base-R reconstruction from the original retained draw file.
args <- commandArgs(TRUE)
stopifnot(length(args) == 2L)
src <- normalizePath(args[[1]], winslash = "/")
out <- normalizePath(args[[2]], winslash = "/")
d <- read.csv(file.path(src, "draws.csv"), stringsAsFactors = FALSE)
d <- d[d$comparison == "fixed_gross_flow" & d$quantity == "mean_imbalance", ]
p <- read.csv(file.path(src, "point.csv"), stringsAsFactors = FALSE)
p <- p[p$comparison == "fixed_gross_flow" & p$quantity == "mean_imbalance", ]
old <- read.csv(file.path(src, "response_intervals.csv"), stringsAsFactors = FALSE)
old <- old[old$comparison == "fixed_gross_flow" & old$quantity == "mean_imbalance", ]
py <- read.csv(file.path(out, "event-means.csv"), stringsAsFactors = FALSE)
pys <- read.csv(file.path(out, "sup-t6-sensitivity.csv"), stringsAsFactors = FALSE)
pyhalf <- read.csv(file.path(out, "split-half-diagnostics.csv"), stringsAsFactors = FALSE)
py_mc <- read.csv(file.path(out, "monte-carlo-endpoint-bounds.csv"), stringsAsFactors = FALSE)
events <- paste0("E", seq_len(6))
stopifnot(nrow(d) == 30000L, nrow(py) == 6L, all(py$family_size == 6), all(py$n_ok == 5000))
D <- vapply(events, function(e) {
  z <- d[d$event == e, ]; z <- z[order(z$rep_id), ]
  stopifnot(identical(z$rep_id, seq_len(5000)), all(z$seed == 20260915L + z$rep_id))
  100 * z$change
}, numeric(5000))
hat <- 100 * p$change[match(events, p$event)]
q6 <- apply(D, 2, quantile, probs = c(.025 / 6, 1 - .025 / 6), type = 7, names = FALSE)
q12 <- apply(D, 2, quantile, probs = c(.025 / 12, 1 - .025 / 12), type = 7, names = FALSE)
s <- apply(D, 2, sd)
maximum <- apply(abs(sweep(sweep(D, 2, hat), 2, s, "/")), 1, max)
critical <- unname(quantile(maximum, .95, type = 7))
lo <- hat - critical * s; hi <- hat + critical * s
half1 <- apply(D[1:2500, ], 2, quantile, probs = c(.025 / 6, 1 - .025 / 6), type = 7, names = FALSE)
half2 <- apply(D[2501:5000, ], 2, quantile, probs = c(.025 / 6, 1 - .025 / 6), type = 7, names = FALSE)
py <- py[match(events, py$event), ]; pys <- pys[match(events, pys$event), ]
old <- old[match(events, old$event), ]; pyhalf <- pyhalf[match(events, pyhalf$event), ]
errors <- c(
  estimates = max(abs(hat - py$mean_I_change_hat_pp)),
  new_bounds = max(abs(q6 - rbind(py$primary_ci_low_pp, py$primary_ci_high_pp))),
  legacy_bounds = max(abs(q12 - 100 * rbind(old$simultaneous_lower, old$simultaneous_upper))),
  sup_t_critical = max(abs(critical - pys$critical_value)),
  sup_t_bounds = max(abs(c(lo - pys$sup_t_low_pp, hi - pys$sup_t_high_pp))),
  split_half = max(abs(c(half1 - rbind(pyhalf$first2500_low_pp, pyhalf$first2500_high_pp), half2 - rbind(pyhalf$last2500_low_pp, pyhalf$last2500_high_pp))))
)
for (i in seq_len(nrow(py_mc))) {
  r <- py_mc[i, ]; prob <- r$target_probability
  ranks <- c(qbinom(.025, 5000, prob), qbinom(.975, 5000, prob) + 1)
  stopifnot(all(ranks == c(r$mc95_lower_rank_1based, r$mc95_upper_rank_1based)))
  z <- sort(D[, r$event]); endpoints <- z[ranks]
  stopifnot(max(abs(endpoints - c(r$mc95_low_pp, r$mc95_high_pp))) < 2e-10)
}
stopifnot(all(is.finite(errors)), max(errors) < 2e-10)
write.csv(data.frame(check = names(errors), max_abs_error = unname(errors)), file.path(out, "independent-verification.csv"), row.names = FALSE)
writeLines(c("INDEPENDENT_R_PASS", sprintf("All six estimates, new bounds, legacy bounds, central sup-t bounds, split-half endpoints and Monte Carlo rank bounds reproduced; max error %.17g.", max(errors)), sprintf("Base R quantile(type=7); critical %.17g; split-half maximum %.17g pp.", critical, max(abs(half1-half2)))), file.path(out, "independent-verification.txt"))
writeLines(capture.output(sessionInfo()), file.path(out, "R-sessionInfo.txt"))
cat("INDEPENDENT_R_PASS\n")
