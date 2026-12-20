#!/usr/bin/env Rscript
# Small numerical fixture for the production endpoint acceptance/mode checks.
# No manuscript data and no full model fitting are used here.
script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
HERE <- dirname(normalizePath(script, mustWork = TRUE))
source(file.path(HERE, "baseline_lib.R")); baseline_load_libraries(HERE)
grid_compile()
set.seed(911)
cluster <- rep(seq_len(50), each = 16)
x <- rnorm(length(cluster)); u <- rnorm(50, sd = 1.3)
d <- data.frame(x = x, z0 = rbinom(length(cluster), 1, plogis(-.6 + .5 * x + u[cluster])),
                wallet_episode = factor(cluster))
# Restrict the fixture to two fixed predictors, while exercising the production
# exact-part fitter, independent starts, refined integration and mode score check.
tp_design <- function(d, events) model.matrix(~ x, d)
fit <- baseline_exact_part(d, "z0", list(cond = c("(Intercept)" = -.5, x = .4), re_sd = 1), point = TRUE)
stopifnot(fit$diagnostics$max_abs_grad < 1e-3,
          fit$diagnostics$mode_max_abs_score < 1e-6,
          all(is.finite(fit$snapshot$ranef)), length(fit$snapshot$ranef) == 50L)
cat(sprintf("PASS synthetic endpoint: max score %.3g, posterior-mode score %.3g, seconds %.2f\n",
            fit$diagnostics$max_abs_grad, fit$diagnostics$mode_max_abs_score, fit$diagnostics$seconds))
