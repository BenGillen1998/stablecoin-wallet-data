# Response-scale calculations shared by the point and every bootstrap draw.
# The accepted November 20 extraction supplies this definition of balance.
ne_balanced <- function(eta0, eta1, etaI, sigma, q = .1) {
  stopifnot(all(is.finite(c(eta0, eta1, etaI, sigma))), all(sigma > 0),
            length(q) == 1L, q > 0, q < 1)
  p0 <- plogis(eta0)
  p0 + (1 - p0) * (1 - plogis(eta1)) * pnorm((qlogis(q) - etaI) / sigma)
}
ne_coef <- function(b, name) {
  if (sum(names(b) == name) != 1L || !is.finite(b[[name]]))
    stop("Missing/nonfinite coefficient: ", name)
  unname(b[[name]])
}
ne_predictions <- function(d, parts, dF, rep_id = 0L, seed = NA_integer_) {
  stopifnot(identical(names(parts), c("Z0", "Z1", "INT")))
  X <- tp_design(d, TRUE)
  eta <- lapply(parts, function(s) tp_eta(s, X, d$wallet_episode))
  sigma <- tp_disp(parts$INT, TP_SPEC$LN, d)
  ans <- list()
  for (e in colnames(d$EV)) {
    rows <- d$EV[, e] == 1
    if (!any(rows)) stop("No active observations in event: ", e)
    de <- vapply(parts, function(s) ne_coef(s$cond, paste0("EV", e)), 0)
    lam <- vapply(parts, function(s) ne_coef(s$cond, "log_amount_c"), 0)
    f <- ne_coef(dF, e)
    ev <- lapply(eta, function(z) z[rows]); sg <- sigma[rows]
    y1 <- list(mean_imbalance = tp_mean_I(ev$Z0, ev$Z1, ev$INT, sg, "LN"),
               balanced_probability = ne_balanced(ev$Z0, ev$Z1, ev$INT, sg))
    for (comparison in c("fixed_gross_flow", "gross_flow_scaled")) {
      shift <- if (comparison == "fixed_gross_flow") de else de + lam * f
      ref <- Map(function(z, s) z - s, ev, shift)
      y0 <- list(mean_imbalance = tp_mean_I(ref$Z0, ref$Z1, ref$INT, sg, "LN"),
                 balanced_probability = ne_balanced(ref$Z0, ref$Z1, ref$INT, sg))
      for (quantity in names(y1)) {
        values <- c(y1[[quantity]], y0[[quantity]])
        stopifnot(all(is.finite(values)), all(values >= 0 & values <= 1))
        ans[[length(ans) + 1L]] <- data.frame(rep_id = rep_id, seed = seed, event = e,
          comparison = comparison, quantity = quantity, event_level = mean(y1[[quantity]]),
          reference_level = mean(y0[[quantity]]), change = mean(y1[[quantity]] - y0[[quantity]]),
          n_event = sum(rows), delta_F = f, stringsAsFactors = FALSE)
      }
    }
  }
  out <- do.call(rbind, ans)
  stopifnot(nrow(out) == 24L, !anyDuplicated(out[c("event", "comparison", "quantity")]),
            max(abs(out$change - (out$event_level - out$reference_level))) < 1e-13)
  out
}
ne_compare_original_mean <- function(out, stored) {
  x <- out[out$quantity == "mean_imbalance", ]
  ix <- match(paste(x$event, x$comparison, sep = "::"), stored$contrast_id)
  stopifnot(nrow(x) == 12L, !anyNA(ix), !anyDuplicated(ix))
  err <- max(abs(x$event_level - stored$mean_I_event[ix]),
             abs(x$reference_level - stored$mean_I_comparator[ix]),
             abs(x$change - stored$mean_I_change_hat[ix]))
  stopifnot(is.finite(err), err < 1e-10,
            identical(as.integer(x$n_event), as.integer(stored$n_event_active_wallet_weeks[ix])))
  err
}
