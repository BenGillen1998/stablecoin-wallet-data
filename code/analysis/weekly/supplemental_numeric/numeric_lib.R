# Event endpoint likelihood integration sensitivity; point estimates only.
NUM_PINS <- c(hier_lib.R = "57ba827158bd7e589a926c8e97de7dd1",
  hier_fit_lib.R = "e69875af8cb87f8e3f62122dcf553ea8", hier_boot_lib.R = "563a139a30b8c926b3fc29698aabf71b",
  event_windows.R = "10e2eed86a7d1710899f621ed3eb3b3c", tp_lib.R = "e99f930802a36838c1f81ac05f90f2f0",
  grid_glmm.R = "c608a63c1261bacb0a7b63c461b5e6b3", event_predictions.R = "c620a3ba60f7aea113853c34ded6255e")
numeric_load <- function(here) for (nm in names(NUM_PINS)) {
  p <- file.path(here, "vendor", nm)
  stopifnot(file.exists(p), identical(unname(tools::md5sum(p)), NUM_PINS[[nm]]))
  sys.source(p, envir = .GlobalEnv)
}
numeric_save <- function(x, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(path, ".", Sys.getpid(), ".tmp"); saveRDS(x, tmp, version = 3)
  if (!file.rename(tmp, path)) stop("Atomic rename failed: ", path)
}
numeric_fit_ok <- function(f) isTRUE(f$converged) && identical(f$convergence, 0L) &&
  is.finite(f$max_abs_grad) && f$max_abs_grad < 1e-3 &&
  all(is.finite(f$par)) && is.finite(f$logLik) && length(f$logLik_history) >= 2L &&
  abs(diff(tail(f$logLik_history, 2))) < 1e-6
numeric_endpoint <- function(d, response, start, checkpoint) {
  X <- tp_design(d, TRUE)
  stopifnot(identical(colnames(X), names(start$cond)), is.finite(start$re_sd), start$re_sd > 0)
  S <- grid_setup(X, d[[response]], d$wallet_episode)
  diagnostics <- list(response = response, n = nrow(d), ok = FALSE)
  t0 <- proc.time()[["elapsed"]]
  warm <- grid_fit_restart(S, c(unname(start$cond), log(start$re_sd)), tol = 1e-6, max_fits = 6L)
  diagnostics$warm <- warm; numeric_save(diagnostics, checkpoint)
  cold_start <- numeric(ncol(X) + 1L)
  cold_start[1] <- qlogis((sum(d[[response]]) + .5) / (nrow(d) + 1))
  cold_start[length(cold_start)] <- log(2)
  cold <- grid_fit_restart(S, cold_start, tol = 1e-6, max_fits = 6L)
  diagnostics$cold <- cold
  diagnostics$independent_loglik_gap <- abs(warm$logLik - cold$logLik)
  numeric_save(diagnostics, checkpoint)
  if (!numeric_fit_ok(warm) || !numeric_fit_ok(cold) || diagnostics$independent_loglik_gap >= 1e-5)
    stop("Independent event endpoint fits failed acceptance/agreement: ", response)
  f <- if (cold$logLik > warm$logLik) cold else warm
  finer <- grid_setup(X, d[[response]], d$wallet_episode, zstep = .0025, zmax = 9, prune = 55)
  evaluation <- grid_eval(f$par, finer)
  diagnostics$refinement <- c(loglik_gap = abs(evaluation$value - f$logLik),
                              gradient_gap = max(abs(evaluation$gradient - f$gradient)))
  diagnostics$information_eigenvalues <- eigen(-grid_hessian(f$par, S), symmetric = TRUE, only.values = TRUE)$values
  numeric_save(diagnostics, checkpoint)
  stopifnot(diagnostics$refinement[["loglik_gap"]] < 1e-5,
    diagnostics$refinement[["gradient_gap"]] < 1e-4,
    all(is.finite(diagnostics$information_eigenvalues)), min(diagnostics$information_eigenvalues) > 0)
  snap <- grid_snap(f$par, colnames(X), f$logLik); snap$ranef <- grid_modes(f$par, S)
  eta <- drop(S$X %*% snap$cond); u <- unname(snap$ranef[S$clusters])
  cl <- rep(seq_len(S$nclus), S$ce - S$cs)
  score <- drop(rowsum(S$y - plogis(eta + u[cl]), cl, reorder = FALSE)) - u / snap$re_sd^2
  diagnostics$mode_max_abs_score <- max(abs(score))
  stopifnot(diagnostics$mode_max_abs_score < 1e-6)
  diagnostics$seconds <- proc.time()[["elapsed"]] - t0
  diagnostics$ok <- TRUE; diagnostics$selected <- f; diagnostics$snapshot <- snap
  numeric_save(diagnostics, checkpoint)
  diagnostics
}
