#!/usr/bin/env Rscript
# Deterministic acceptance and prediction checks; no real-data fit or compilation.
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))))
source(file.path(here, "numeric_lib.R")); numeric_load(here)
f <- list(converged = TRUE, convergence = 0L, max_abs_grad = 1e-4,
          par = c(0, 1), logLik = -10, logLik_history = c(-10.0000001, -10))
stopifnot(numeric_fit_ok(f))
g <- f; g$max_abs_grad <- .01; stopifnot(!numeric_fit_ok(g))
g <- f; g$logLik_history <- c(-10.01,-10); stopifnot(!numeric_fit_ok(g))
g <- f; g$convergence <- 1L; stopifnot(!numeric_fit_ok(g))
stopifnot(abs(ne_balanced(0, 0, qlogis(.1), 2) - .625) < 1e-14)
# Event coefficients must remain inside the design used by exact integration.
d <- data.frame(CAL = 0, TEN = 0, ETHPRICE_z = 0, T6MFF_z = 0, log_amount_c = seq(-1,1,length.out=12),
  role = factor(rep(c("a","b"),6)), wallet_episode = factor(rep(c("w1","w2"),6)))
d$EV <- diag(6)[rep(1:6,each=2),]; colnames(d$EV) <- paste0("E",1:6)
X <- tp_design(d, TRUE); stopifnot(all(paste0("EVE",1:6) %in% colnames(X)))
S <- grid_setup(X, rep(c(0L,1L),6), d$wallet_episode)
stopifnot(ncol(S$X) == ncol(X), identical(colnames(S$X), colnames(X)))
cat("TEST_PASS numerical acceptance thresholds, mixture prediction, full event design\n")
