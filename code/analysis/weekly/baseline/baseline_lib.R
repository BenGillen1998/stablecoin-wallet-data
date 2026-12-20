# Release-only path bootstrap; statistical expressions below are unchanged.
local({
  f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value=TRUE)[1])
  d <- dirname(normalizePath(f, winslash="/", mustWork=TRUE))
  while (!file.exists(file.path(d, "portable_paths.R"))) {
    parent <- dirname(d)
    if (identical(parent,d)) stop("Cannot locate weekly/portable_paths.R")
    d <- parent
  }
  sys.source(file.path(d,"portable_paths.R"), .GlobalEnv)
})
# No-epsilon baseline refits. Source through baseline_worker.R/baseline_merge.R.
# The $1 filter, wallet roster, row order, predictor bases and centering stay fixed.
BASELINE_VERSION <- "no_epsilon_baseline_20261123_v1"
BASELINE_SEED <- 20260915L
BASELINE_PILOT <- c(1L, 113L, 333L, 374L)
BASELINE_DIRECT_DEFAULT <- weekly_data("reviewer_20261106/tc/direct/reps")
BASELINE_LIBRARIES <- c("rt_lib.R", "hier_lib.R", "hier_fit_lib.R", "hier_boot_lib.R",
                        "event_windows.R", "tp_lib.R", "t05_lib.R", "grid_glmm.R",
                        "model_helpers.R")

baseline_load_libraries <- function(here) {
  pins <- read.csv(file.path(here, "vendor_pins.csv"), stringsAsFactors = FALSE,
                   fileEncoding = "UTF-8-BOM")
  stopifnot(setequal(pins$name, BASELINE_LIBRARIES))
  for (f in BASELINE_LIBRARIES) {
    p <- file.path(here, "vendor", f)
    stopifnot(unname(tools::md5sum(p)) == pins$md5[match(f, pins$name)])
    sys.source(p, envir = .GlobalEnv)
  }
  invisible(pins)
}

baseline_assert <- function(ok, message) {
  if (length(ok) != 1L || is.na(ok) || !isTRUE(ok)) stop(message, call. = FALSE)
}

baseline_atomic <- function(x, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(path, ".", Sys.getpid(), ".tmp")
  saveRDS(x, tmp)
  baseline_assert(file.rename(tmp, path), paste("Cannot install output", path))
}

baseline_provenance <- function(here, manifest) {
  m <- read.csv(manifest, stringsAsFactors = FALSE)
  baseline_assert(all(c("name", "path", "md5") %in% names(m)), "Manifest needs name,path,md5")
  baseline_assert(!anyDuplicated(m$name), "Duplicate manifest input names")
  baseline_assert(all(c("original_panel", "metadata") %in% m$name), "Missing original_panel or metadata")
  for (j in seq_len(nrow(m))) {
    baseline_assert(file.exists(m$path[j]), paste("Missing input", m$path[j]))
    baseline_assert(unname(tools::md5sum(m$path[j])) == m$md5[j], paste("Input hash mismatch", m$name[j]))
  }
  fs <- c("baseline_lib.R", "baseline_worker.R", "baseline_merge.R", "vendor_pins.csv",
          file.path("vendor", BASELINE_LIBRARIES))
  list(version = BASELINE_VERSION,
       inputs = stats::setNames(m$md5, m$name),
       scripts = stats::setNames(unname(tools::md5sum(file.path(here, fs))), fs),
       package_versions = vapply(c("glmmTMB", "TMB", "Rcpp", "Matrix"), function(p) as.character(packageVersion(p)), ""),
       R_version = paste(R.version$major, R.version$minor, sep = "."),
       direct_reps = Sys.getenv("BASELINE_DIRECT_REPS", BASELINE_DIRECT_DEFAULT),
       seed_base = BASELINE_SEED, rep_ids = TP_IDS,
       rng = c("Mersenne-Twister", "Inversion", "Rejection"))
}

baseline_certified_sample <- function(S, id, provenance) {
  f <- file.path(provenance$direct_reps, sprintf("rep_%05d.rds", id))
  baseline_assert(file.exists(f), paste("Missing certified sample", f))
  x <- readRDS(f)
  baseline_assert(identical(as.integer(S$source_row), as.integer(x$sample_rows)),
                  paste("Wallet sample differs from certified direct draw", id))
  list(path = f, md5 = unname(tools::md5sum(f)), rep_id = id)
}

baseline_inputs <- function(manifest) {
  m <- read.csv(manifest, stringsAsFactors = FALSE)
  p <- stats::setNames(m$path, m$name)
  H0 <- readRDS(p[["original_panel"]]); P <- readRDS(p[["metadata"]])
  H0$source_row <- seq_len(nrow(H0))
  baseline_assert(all(c("keys", "bases", "centre", "events") %in% names(P)), "Metadata lacks frozen model settings")
  baseline_assert(nrow(H0) == 122511L && sum(H0$H_S == 1L) == 49617L, "Unexpected original panel dimensions")
  baseline_assert(length(unique(H0$wallet_episode)) == 1163L, "Observation-period roster changed")
  baseline_assert(all(c("M_S_raw", "M_S", "A_S", "H_S") %in% names(H0)), "Original panel lacks raw imbalance")
  active <- which(H0$H_S == 1L)
  old <- H0$M_S[active]; raw <- H0$M_S_raw[active]
  baseline_assert(all(is.finite(raw) & raw >= 0 & raw <= 1), "Invalid raw active imbalance")
  baseline_assert(identical(as.integer(c(sum(old == 0), sum(old == 1), sum(old > 0 & old < 1))),
                            c(10678L, 4512L, 34427L)), "Original endpoint counts do not match corrected panel")
  baseline_assert(identical(as.integer(c(sum(raw == 0), sum(raw == 1), sum(raw > 0 & raw < 1))),
                            c(4427L, 4514L, 40676L)), "Raw endpoint counts do not match audited panel")
  baseline_assert(sum(old < .1) == 34839L && sum(raw < .1) == 34811L, "Raw threshold counts changed")
  H <- H0
  # Change the fitting response explicitly, without filtering/clipping/rounding.
  H$M_S <- H$M_S_raw
  H$source_row <- seq_len(nrow(H))
  baseline_assert(identical(H[P$keys], H0[P$keys]) && identical(H$A_S, H0$A_S), "Predictors or flows changed")
  if ("prepared_panel" %in% names(p)) {
    HP <- readRDS(p[["prepared_panel"]])
    HP$source_row <- seq_len(nrow(HP))
    baseline_assert(identical(HP[P$keys], H0[P$keys]) && identical(HP$A_S, H0$A_S), "Prepared panel changed predictors/flow")
    baseline_assert(identical(HP$M_S, H$M_S), "Prepared panel does not use exact raw imbalance")
  }
  previous <- if ("previous_noepsilon" %in% names(p)) readRDS(p[["previous_noepsilon"]]) else NULL
  if (!is.null(previous)) {
    baseline_assert(identical(previous$keys, P$keys) && identical(previous$bases, P$bases) &&
                      identical(previous$centre, P$centre), "Previous no-epsilon fit changed frozen settings")
  }
  list(H = H, metadata = P, previous = previous,
       audit = data.frame(construction = c("recoded", "raw"), n = length(raw),
                          zero = c(sum(old == 0), sum(raw == 0)), one = c(sum(old == 1), sum(raw == 1)),
                          interior = c(sum(old > 0 & old < 1), sum(raw > 0 & raw < 1)),
                          below_01 = c(sum(old < .1), sum(raw < .1))))
}

baseline_frames <- function(H, P) {
  # eps=0 documents that no epsilon rule belongs to this analysis. asset_long's
  # magnitude branch reads M_S directly; assert its values/order before any fit.
  fr <- tp_frames(H, P$keys, 0, P$centre, P$events, P$bases)
  raw <- H$M_S_raw[H$H_S == 1L]
  baseline_assert(identical(fr$all$value, raw), "Frame altered or reordered raw imbalance")
  baseline_assert(nrow(fr$di) == sum(raw > 0 & raw < 1) && all(is.finite(fr$di$ly)), "Interior transformation invalid")
  baseline_assert(identical(colnames(tp_design(fr$all, FALSE)), names(P$base$Z0$cond)), "Frozen design changed")
  fr
}

baseline_snapshot_parameters <- function(parts) {
  do.call(rbind, lapply(names(parts), function(tag) {
    s <- parts[[tag]]
    z <- c(s$cond, period_sd = s$re_sd,
           if (length(s$disp)) c(interior_sigma = exp(unname(s$disp))))
    data.frame(part = tag, term = names(z), estimate = unname(z), row.names = NULL)
  }))
}

baseline_counts <- function(fr) {
  do.call(rbind, lapply(T5_GROUPS, function(g) {
    v <- fr$all$value[as.character(fr$all$role) == g]
    data.frame(category = g, n = length(v), zero = sum(v == 0), one = sum(v == 1),
               interior = sum(v > 0 & v < 1),
               zero_separation = length(v) == 0L || all(v == 0) || all(v != 0),
               one_separation = !any(v > 0) || all(v[v > 0] == 1) || all(v[v > 0] != 1))
  }))
}

baseline_exact_part <- function(dd, y, start, point = FALSE) {
  X <- tp_design(dd, FALSE)
  baseline_assert(identical(colnames(X), names(start$cond)), "Endpoint start design mismatch")
  S <- grid_setup(X, dd[[y]], dd$wallet_episode)
  pv <- function(s) c(unname(s$cond), log(s$re_sd))
  t0 <- proc.time()[["elapsed"]]
  fit_ok <- function(f) isTRUE(f$converged) && f$convergence == 0L &&
    is.finite(f$max_abs_grad) && f$max_abs_grad < 1e-3 &&
    all(is.finite(f$par)) && is.finite(f$logLik) && length(f$logLik_history) >= 2L &&
    abs(diff(tail(f$logLik_history, 2))) < 1e-6
  f <- grid_fit_restart(S, pv(start), tol = 1e-6, max_fits = 6L)
  attempts <- list(warm = f)
  # A deterministic independent start is checked for the observed fit, and is
  # a recovery on the SAME bootstrap sample if the warm fit fails acceptance.
  if (point || !fit_ok(f)) {
    p0 <- numeric(ncol(X) + 1L)
    p0[1] <- qlogis((sum(dd[[y]]) + .5) / (nrow(dd) + 1)); p0[length(p0)] <- log(2)
    f2 <- grid_fit_restart(S, p0, tol = 1e-6, max_fits = 6L)
    attempts$cold <- f2
    if (point) baseline_assert(fit_ok(f2) && fit_ok(f) && abs(f$logLik - f2$logLik) < 1e-5,
                              paste("Independent endpoint starts disagree:", y))
    if (fit_ok(f2) && (!fit_ok(f) || f2$logLik > f$logLik)) f <- f2
  }
  baseline_assert(fit_ok(f), paste("Endpoint did not pass strict acceptance:", y))
  diagnostics <- list(attempts = attempts, max_abs_grad = f$max_abs_grad,
                      restart_gain = abs(diff(tail(f$logLik_history, 2))))
  if (point) {
    fine <- grid_setup(X, dd[[y]], dd$wallet_episode, zstep = .0025, zmax = 9, prune = 55)
    ev <- grid_eval(f$par, fine)
    diagnostics$refinement <- c(loglik_gap = abs(ev$value - f$logLik), gradient_gap = max(abs(ev$gradient - f$gradient)))
    baseline_assert(diagnostics$refinement[1] < 1e-5 && diagnostics$refinement[2] < 1e-4,
                    paste("Endpoint integration refinement failed:", y))
    diagnostics$information_eigenvalues <- eigen(-grid_hessian(f$par, S), symmetric = TRUE, only.values = TRUE)$values
    baseline_assert(all(is.finite(diagnostics$information_eigenvalues)) && min(diagnostics$information_eigenvalues) > 0,
                    paste("Point endpoint observed information is not positive:", y))
  }
  s <- grid_snap(f$par, colnames(X), f$logLik)
  s$ranef <- grid_modes(f$par, S)
  # Check modes by the strictly concave posterior score, independently of the
  # routine's iteration limit, before using them for calibration summaries.
  eta <- drop(S$X %*% s$cond); u <- unname(s$ranef[S$clusters])
  cluster <- rep(seq_len(S$nclus), S$ce - S$cs)
  score <- drop(rowsum(S$y - plogis(eta + u[cluster]), cluster, reorder = FALSE)) - u / s$re_sd^2
  diagnostics$mode_max_abs_score <- max(abs(score))
  baseline_assert(diagnostics$mode_max_abs_score < 1e-6, "Conditional modes failed posterior score check")
  diagnostics$seconds <- proc.time()[["elapsed"]] - t0
  list(snapshot = s, diagnostics = diagnostics)
}

# Same standardized estimands as tp_std, with denser integration and no clipping
# of the interior mean at +/-60. The balanced probability uses its closed-form
# normal CDF. Direct quadrature at point/pilot verifies the numerical calculation.
baseline_marginal <- function(base, d, direct = FALSE) {
  X <- tp_design(d, FALSE); audits <- list()
  curve <- function(s, sd, tag) {
    a <- role_coef(s$cond); f <- drop(X %*% s$cond) - unname(a[as.character(d$role)])
    used <- unlist(lapply(T5_GROUPS, function(g) f + a[[g]]), use.names = FALSE)
    z <- seq(-9, 9, length.out = 721L); w <- dnorm(z); w <- w / sum(w)
    rg <- range(c(used, -8 * sd - 40, 8 * sd + 40))
    grid <- seq(floor(rg[1]), ceiling(rg[2]) + .025, by = .025)
    val <- vapply(grid, function(e) sum(w * plogis(e + sd * z)), 0)
    fn <- splinefun(grid, val, method = "monoH.FC")
    if (direct) {
      xx <- unique(as.numeric(quantile(used, seq(0, 1, length.out = 17), names = FALSE)))
      yy <- vapply(xx, function(e) integrate(function(z) plogis(e + sd * z) * dnorm(z),
                                              -10, 10, subdivisions = 1000L, rel.tol = 1e-10, abs.tol = 1e-11)$value, 0)
      gap <- max(abs(fn(xx) - yy))
      baseline_assert(is.finite(gap) && gap < 1e-6, paste("Prediction integration failed:", tag, gap))
      audits[[tag]] <<- data.frame(part = tag, eta = xx, interpolated = fn(xx), direct = yy, error = fn(xx) - yy)
    }
    fn
  }
  sig <- exp(unname(base$INT$disp)); tot <- sqrt(sig^2 + base$INT$re_sd^2)
  T <- list(P0 = curve(base$Z0, base$Z0$re_sd, "Z0"), p1 = curve(base$Z1, base$Z1$re_sd, "Z1"),
            m = curve(base$INT, tot, "interior_mean"),
            F = function(e, q = .1) pnorm((qlogis(q) - e) / tot), sig = sig, tot = tot)
  list(table = T, audit = if (length(audits)) do.call(rbind, audits) else NULL)
}

baseline_one <- function(fr, P, starts, point = FALSE, direct = FALSE) {
  t0 <- proc.time()[["elapsed"]]
  li <- tp_fit("LN", fr, P$bases, FALSE)
  baseline_assert(!is.null(li$fit), "Gaussian interior failed retry ladder")
  interior <- tp_snapshot(li$fit)
  eta_gap <- tp_check_eta(li$fit, interior, fr$di, FALSE)
  rm_fit <- li$fit; li$fit <- NULL; rm(rm_fit)
  e0 <- baseline_exact_part(fr$all, "z0", starts$Z0, point)
  e1 <- baseline_exact_part(fr$d1, "z1", starts$Z1, point)
  base <- list(Z0 = e0$snapshot, Z1 = e1$snapshot, INT = interior)
  tables <- baseline_marginal(base, fr$all, direct = direct || point)
  std <- tp_std(fr$all, base, tables$table)
  baseline_assert(all(is.finite(as.matrix(std[-1]))) && all(as.matrix(std[-1]) >= 0 & as.matrix(std[-1]) <= 1),
                  "Non-finite/out-of-range standardized prediction")
  shares <- tp_quantities("LN", base, NULL, fr, NULL, c(T5_GROUPS, "All"))$shares
  weights <- table(factor(as.character(fr$all$role), levels = T5_GROUPS))
  all_share <- sum(std$lt_marg * as.numeric(weights[std$category])) / sum(weights)
  list(ok = TRUE, base = base, std_exact = std, shares = shares,
       fitted_all_share = all_share, category_weights = weights, counts = baseline_counts(fr),
       parameters = baseline_snapshot_parameters(base),
       integration_audit = tables$audit,
       diagnostics = list(Z0 = e0$diagnostics, Z1 = e1$diagnostics,
                          INT = c(li, list(eta_gap = eta_gap))),
       seconds = proc.time()[["elapsed"]] - t0)
}

baseline_contrasts <- function(s, reference = "Unidentified") {
  g <- setdiff(T5_GROUPS, reference)
  z <- c(s$E_marg[match(g, s$category)] - s$E_marg[s$category == reference],
         s$lt_marg[match(g, s$category)] - s$lt_marg[s$category == reference])
  stats::setNames(z, c(paste("mean_I", g, sep = "::"), paste("balanced_probability", g, sep = "::")))
}
