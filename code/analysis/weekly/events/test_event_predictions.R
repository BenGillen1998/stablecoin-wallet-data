#!/usr/bin/env Rscript
# Small deterministic checks only: no model fitting or manuscript data required.
this <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))))
source(file.path(this, "event_common.R"))
stopifnot(abs(ne_balanced(0, 0, qlogis(.1), 2) - .625) < 1e-14)
# Tiny strictly positive imbalances must remain in the interior, not become zeros.
v <- c(0, 1e-12, 5e-7, 1e-6, .1, 1)
H <- data.frame(wallet_episode = factor(rep(c("w1_ep1", "w2_ep1"), each = 3)),
  t_num = 1:6, tenure = 1:6, ETHPRICE_z = 0, T6MFF_z = 0,
  role = factor(rep(c("a", "b"), each = 3)), source_row = 1:6,
  A_E = 0, A_S = 2, H_E = 0L, H_S = 1L, M_E = NA_real_, M_S = v,
  M_S_raw = v, D_E = NA_integer_, D_S = NA_integer_)
keys <- c("wallet_episode", "t_num", "tenure", "ETHPRICE_z", "T6MFF_z", "role", "source_row")
bs <- build_bases(H, 2, 2)
fr <- tp_frames(H, keys, 0, c(Stablecoin = log(2)), EVENTS_FORMAL, bs)
ne_frame_gate(H, fr)
stopifnot(nrow(fr$di) == 4L, nrow(fr$d1) == 5L, sum(fr$all$z0) == 1L)
# Six synthetic events, with known linear predictors and zero period intercepts.
d <- data.frame(CAL = 0, TEN = 0, ETHPRICE_z = 0, T6MFF_z = 0,
  log_amount_c = seq(-1, 1, length.out = 12), role = factor(rep(c("a", "b"), 6)),
  wallet_episode = factor(rep(c("w1", "w2"), 6)))
d$EV <- diag(6)[rep(1:6, each = 2), ]; colnames(d$EV) <- paste0("E", 1:6)
X <- tp_design(d, TRUE)
snap <- list(cond = setNames(rep(0, ncol(X)), colnames(X)), disp = c("(Intercept)" = log(1.7)),
             ranef = c(w1 = 0, w2 = 0))
parts <- list(Z0 = snap, Z1 = snap, INT = snap)
dF <- setNames(rep(.4, 6), colnames(d$EV))
out <- ne_predictions(d, parts, dF)
stopifnot(max(abs(out$change)) < 1e-14)
parts$INT$cond["log_amount_c"] <- .3
parts$INT$cond[paste0("EVE", 1:6)] <- .2
out <- ne_predictions(d, parts, dF)
eta <- lapply(parts, function(s) tp_eta(s, X, d$wallet_episode))
old <- tp_event_contrasts(parts, dF, d$EV, eta$Z0, eta$Z1, eta$INT, rep(1.7, 12), "LN")
stopifnot(ne_compare_original_mean(out, old) < 1e-13)
# Independent integration of the interior density for the first fixed-flow mean.
ei <- eta$INT[1:2]
int <- function(m) integrate(function(z) plogis(m + 1.7 * z) * dnorm(z), -Inf, Inf,
                             rel.tol = 1e-11)$value
manual <- mean(.5 * (.5 + .5 * vapply(ei, int, 0))) -
          mean(.5 * (.5 + .5 * vapply(ei - .2, int, 0)))
row <- out$event == "E1" & out$comparison == "fixed_gross_flow" & out$quantity == "mean_imbalance"
stopifnot(abs(out$change[row] - manual) < 1e-10)
cat("TEST_PASS exact endpoint subsets, paired shifts, balance mixture, independent mean integration\n")
