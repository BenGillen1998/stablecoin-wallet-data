#!/usr/bin/env Rscript
# ============================================================
# hier_fit_lib.R -- fitting and derived-quantity core for TASK A (A1-A4).
#
# hier_fit.R sources this; test_hier_fit.R exercises it directly. Everything
# here that turns a fit into a NUMBER THE PAPER PRINTS lives in this file, so
# each of those numbers can be checked against a simulation whose truth is known
# rather than against another run of the same code.
#
# ---------------------------------------------------------------------------
# THE ns() BASES ARE FROZEN ON THE FULL PANEL, not recomputed per fit. Each of
# A1-A4 is fit on a DIFFERENT subset (all cells / active cells / positive cells
# / M_S > eps), and ns() puts its interior knots at QUANTILES of whatever it is
# handed. Letting each fit choose its own knots would give four different
# calendar bases, so "the week-40 value of q_S" and "the week-40 value of
# E[A_S]" would sit on different objects and could not be read together -- and
# nothing downstream would say so. build_bases() computes the knots ONCE from
# the whole panel and every fit is handed the same vectors.
#
# GLMMTMB ORDERED BETA, verified empirically 2026-09-08 against a simulation
# with known cutpoints (-2.00 / 2.50) and precision (6.0):
#   m$fit$parfull[names == "psi"]  = the TWO RAW LOGIT CUTPOINTS  (psi-, psi+)
#   exp(fixef(m)$disp)             = phi, the beta precision
#   Pr(y = 0) = 1 - plogis(eta - psi1)
#   Pr(y = 1) =     plogis(eta - psi2)
#   middle    = Beta(mu*phi, (1-mu)*phi),  mu = plogis(eta)
# Recovered -2.0045 / 2.4350 / 6.11, and the derived Pr(0), Pr(1), E[y] and
# Pr(y < 0.1) all reproduced the simulation to 3-4 decimals.
#
# THE MEDIAN IS MARGINAL, NOT AN AVERAGE OF CELL MEDIANS. Those are different
# quantities and the difference is not small: on the validation simulation the
# marginal median was 0.3189 (empirical 0.3201) while the mean of per-cell
# medians was 0.3411 -- 6.6% out. The headline "median M_S" is compared against
# the descriptive 0.019, so it has to be the marginal one: average the per-cell
# CDFs, then invert.
# ============================================================

suppressMessages({ library(glmmTMB); library(splines) })

# ---- frozen bases ----------------------------------------------------------
build_bases <- function(panel, df_cal = 10L, df_ten = 6L) {
  kn <- function(x, df) {
    x <- x[is.finite(x)]
    list(knots = unname(quantile(x, probs = seq(0, 1, length.out = df + 1L)[-c(1L, df + 1L)])),
         boundary = range(x))
  }
  list(cal = kn(panel$t_num, df_cal), ten = kn(panel$tenure, df_ten),
       df_cal = df_cal, df_ten = df_ten)
}
ns_cal <- function(x, bs) ns(x, knots = bs$cal$knots, Boundary.knots = bs$cal$boundary)
ns_ten <- function(x, bs) ns(x, knots = bs$ten$knots, Boundary.knots = bs$ten$boundary)

# THE BASES GO IN AS MATRIX COLUMNS, NOT AS A CALL INSIDE THE FORMULA.
# Verified 2026-09-08: a formula containing ns_cal(t_num, BS) fits fine and
# predicts fine with no newdata, but predict(newdata = ...) fails with
# "$ operator is invalid for atomic vectors". R has no makepredictcall method
# for a user function, so the terms object stores the literal call and
# re-evaluates it against newdata, where the BS lookup does not resolve the way
# it did at fit time. Every curve in task A and every replicate in task B
# predicts on newdata, so that path has to work.
#
# Precomputing the basis as a matrix column removes the call from the formula
# altogether: the knots are applied HERE, by this code, with the frozen values,
# and newdata gets its columns the same way. Probed both: matrix columns predict
# correctly on newdata and reproduce identically after saveRDS/readRDS.
attach_bases <- function(df, bs) {
  df$CAL <- ns_cal(df$t_num, bs)
  df$TEN <- ns_ten(df$tenure, bs)
  df
}

# ---- RE block: (sd, cor) with delta-method Wald SEs, ANY dimension ----------
# Generalised from per_group_m1.R's re_block_wald, keeping its convention
# self-check. glmmTMB's theta fill order is not fixed; the 2026-07-31 run
# (slurm 10691272) showed a plausible column-major guess failing to reproduce
# VarCorr on every fit. The guard withholds SEs rather than reporting wrong ones.
pairs_of <- function(n) { if (n < 2L) return(list())
  p <- list(); for (i in 1:(n-1)) for (j in (i+1):n) p[[length(p)+1L]] <- c(i, j); p }

theta_to_sdcor_n <- function(th, n, conv = "col") {
  PR <- pairs_of(n)
  sds <- exp(th[seq_len(n)]); off <- th[-seq_len(n)]
  if (n == 1L) return(sds)
  C <- if (identical(conv, "getcor")) {
    cc <- tryCatch(glmmTMB::get_cor(off, return_val = "mat"), error = function(e) NULL)
    if (is.null(cc)) return(rep(NA_real_, n + length(PR))) else cc
  } else if (identical(conv, "row")) {
    Lt <- diag(n); Lt[upper.tri(Lt)] <- off; stats::cov2cor(t(Lt) %*% Lt)
  } else { L <- diag(n); L[lower.tri(L)] <- off; stats::cov2cor(L %*% t(L)) }
  c(sds, vapply(PR, function(p) C[p[1], p[2]], numeric(1)))
}

re_block_wald_n <- function(m, group) {
  out <- list(est = NULL, se = NULL, order = NULL, note = "ok", n = NA_integer_)
  vcb <- tryCatch(glmmTMB::VarCorr(m)[["cond"]][[group]], error = function(e) NULL)
  if (is.null(vcb)) { out$note <- sprintf("no RE block for '%s'", group); return(out) }
  cm <- as.matrix(vcb); n <- nrow(cm); out$n <- n
  out$order <- rownames(cm)
  PR <- pairs_of(n); k <- n + length(PR)
  cor_mat <- attr(vcb, "correlation"); if (is.null(cor_mat)) cor_mat <- stats::cov2cor(cm)
  ref <- c(sqrt(diag(cm)), vapply(PR, function(p) cor_mat[p[1], p[2]], numeric(1)))
  out$est <- ref; out$se <- rep(NA_real_, k)
  th_all <- tryCatch(m$sdr$par.fixed, error = function(e) NULL)
  if (is.null(th_all)) { out$note <- "no sdreport"; return(out) }
  idx <- which(names(th_all) == "theta")
  if (length(idx) != k) { out$note <- sprintf("theta block len %d != %d", length(idx), k); return(out) }
  th <- th_all[idx]
  conv <- NULL
  for (cand in c("getcor", "col", "row")) {
    g0 <- theta_to_sdcor_n(th, n, cand)
    if (all(is.finite(g0)) && max(abs(g0 - ref)) < 1e-6) { conv <- cand; break }
  }
  if (is.null(conv)) { out$note <- "theta map self-check FAILED -- SEs withheld"; return(out) }
  out$note <- sprintf("ok (theta convention: %s)", conv)
  V <- tryCatch(m$sdr$cov.fixed[idx, idx, drop = FALSE], error = function(e) NULL)
  if (is.null(V) || any(!is.finite(V))) { out$note <- "cov.fixed unavailable"; return(out) }
  J <- matrix(NA_real_, k, k)
  for (j in seq_len(k)) {
    h <- 1e-5 * max(1, abs(th[j])); tp <- th; tm <- th
    tp[j] <- tp[j] + h; tm[j] <- tm[j] - h
    J[, j] <- (theta_to_sdcor_n(tp, n, conv) - theta_to_sdcor_n(tm, n, conv)) / (2 * h)
  }
  s2 <- diag(J %*% V %*% t(J))
  out$se <- ifelse(s2 >= 0, sqrt(s2), NA_real_)
  out$est <- theta_to_sdcor_n(th, n, conv)
  out
}
re_block_names <- function(order) {
  n <- length(order); PR <- pairs_of(n)
  c(paste0("sd_", order),
    vapply(PR, function(p) sprintf("cor_%s__%s", order[p[1]], order[p[2]]), character(1)))
}

# ---- marginalising a curve over the random effects --------------------------
# WHY THIS EXISTS, and why re.form = NA is not good enough here.
#
# A curve evaluated at u = 0 is the POPULATION-TYPICAL wallet. With a small
# random-effect variance that is close to the population average and reads as
# "the" curve. With a LARGE one it is not, because the link is nonlinear and
# Jensen's inequality bites hard.
#
# The 2026-09-08 run made this concrete. A1's both_assets random effect has
# sd = 9.367 on the LOGIT scale. At u = 0 the fitted rho curve sat at 0.0001
# at every week, while the headline mean over cells was 0.376 -- four orders of
# magnitude apart, both correct, and the figure would have shown a flat line at
# zero directly contradicting its own table. Integrating that same linear
# predictor over the fitted RE distribution gives 0.167.
#
# So the emitted curve is the POPULATION AVERAGE, E_u[g(eta + u)], and the u = 0
# version is kept beside it under a _pop suffix. They are different quantities
# and the report names which is which.
#
# Fixed-node Gauss-Hermite-style quadrature on a normal: cheap, deterministic
# (so a bootstrap replicate cannot wobble on the integration), and +/- 8 sd is
# far past where dnorm contributes.
gh_nodes <- function(sd, n = 80L) {
  if (!is.finite(sd) || sd <= 0) return(list(z = 0, w = 1))
  z <- seq(-8, 8, length.out = n)
  w <- dnorm(z); list(z = z * sd, w = w / sum(w))
}
# population-average probability for a logit-link curve
marg_prob <- function(eta, sd, n = 80L) {
  g <- gh_nodes(sd, n)
  vapply(eta, function(e) sum(g$w * plogis(e + g$z)), numeric(1))
}
# population-average mean for a log-link curve. E[exp(eta+u)] = exp(eta+sd^2/2)
# exactly for a Gaussian u, so no quadrature is needed -- and the closed form is
# used deliberately, because at sd = 5.2 (A2's stablecoin block) the correction
# is exp(13.6) ~ 8e5 and a truncated grid would understate it.
marg_logmean <- function(eta, sd) {
  if (!is.finite(sd) || sd <= 0) return(exp(eta))
  exp(eta + sd^2 / 2)
}
# the RE standard deviations of a fitted block, named by level
re_sd_of <- function(m, group) {
  v <- tryCatch(glmmTMB::VarCorr(m)[["cond"]][[group]], error = function(e) NULL)
  if (is.null(v)) return(NULL)
  cm <- as.matrix(v); setNames(sqrt(diag(cm)), rownames(cm))
}
re_sd_lookup <- function(sds, key) {
  if (is.null(sds)) return(NA_real_)
  i <- which(rownames(NULL) == key)
  k <- grep(key, names(sds), fixed = TRUE)
  if (length(k)) unname(sds[k[1]]) else if (length(sds) == 1L) unname(sds[1]) else NA_real_
}

# ---- ordered-beta derived quantities ---------------------------------------
ordbeta_parts <- function(m) {
  pf <- m$fit$parfull
  psi <- unname(pf[names(pf) == "psi"])
  if (length(psi) != 2L) stop("expected 2 ordered-beta cutpoints, got ", length(psi))
  list(psi = sort(psi), phi = exp(unname(fixef(m)$disp))[1])
}

# eta = the linear predictor on the logit scale (population level, re.form = NA,
# or conditional -- the caller decides). Returns per-cell probabilities plus the
# MARGINAL summaries.
# `w` weights the cells (or the quadrature nodes, when this is used to
# MARGINALISE a curve over the random effects: pass eta + u_nodes with the
# quadrature weights and every quantity comes back population-averaged rather
# than evaluated at u = 0).
ordbeta_quantities <- function(eta, psi, phi, thresholds = c(0.1), w = NULL) {
  if (is.null(w)) w <- rep(1 / length(eta), length(eta)) else w <- w / sum(w)
  P0 <- 1 - plogis(eta - psi[1])
  P1 <- plogis(eta - psi[2])
  Pm <- pmax(1 - P0 - P1, 0)
  MU <- plogis(eta)
  Emean <- P1 + Pm * MU
  wmean <- function(x) sum(w * x, na.rm = TRUE) / sum(w[is.finite(x)], na.rm = TRUE)
  Fmar <- function(q) {
    if (!is.finite(q)) return(NA_real_)
    if (q <= 0) return(wmean(P0))
    if (q >= 1) return(1)
    wmean(P0 + Pm * pbeta(q, MU * phi, (1 - MU) * phi))
  }
  thr <- vapply(thresholds, Fmar, numeric(1)); names(thr) <- sprintf("Pr_lt_%g", thresholds)
  # NaN-SAFE. A degenerate ordered-beta fit -- one where the data carry no mass
  # at an endpoint, so a cutpoint runs off to +/-150 on the logit scale -- makes
  # Fmar() non-finite, and `if (NaN >= 0.5)` is an ERROR in R, not FALSE. The
  # first emit run died exactly there. A degenerate fit should surface as NA in
  # the table, where it is visible, rather than as a crash halfway through the
  # emissions.
  f_lo <- Fmar(1e-12); f_hi <- Fmar(1 - 1e-12)
  med <- if (!is.finite(f_lo) || !is.finite(f_hi)) NA_real_
         else if (f_lo >= 0.5) 0
         else if (f_hi < 0.5) 1
         else tryCatch(uniroot(function(q) Fmar(q) - 0.5, c(1e-12, 1 - 1e-12))$root,
                       error = function(e) NA_real_)
  # E[M | M > eps] is needed for the signed-net-flow identity.
  # NOT `w <- Pm + P1` here: that reassigns the WEIGHTS vector in this
  # function's scope, so every weighted summary below would silently use
  # a mass vector as its weights.
  above <- Pm + P1
  Ecut <- if (all(above <= 0)) NA_real_ else
    sum(w * (Pm * MU + P1)) / sum(w * above)
  c(list(Pr0 = wmean(P0), Pr1 = wmean(P1), Emean = wmean(Emean), median = med,
         E_given_gt_eps = Ecut, Pr_gt_eps = wmean(above)), as.list(thr))
}

# ---- the signed-net-flow identity ------------------------------------------
# E[I_S] = (2 Pr(D = 1 | M > eps) - 1) * E[M_S | M > eps] * Pr(M > eps)
# Sign carried by D, magnitude by M, and only cells with a direction contribute.
expected_I <- function(prD, E_M_given, Pr_gt) (2 * prD - 1) * E_M_given * Pr_gt

# ---- fitting so the object SURVIVES saveRDS/readRDS -------------------------
# THE TRAP, verified 2026-09-08. glmmTMB rebuilds its model frame inside
# predict(), and looks the data up BY NAME in the formula's environment. Fit at
# top level and that name lives in globalenv, which saveRDS does not serialize:
# the reloaded object then fails with "object 'PL' not found". This is the same
# defect the benchmark works around by re-assigning `model_data` after loading.
#
# Task B needs predict() on every one of 500 replicates x 4 fits, so a
# workaround applied by hand at every call site is not good enough. Building the
# formula INSIDE a function frame puts the data and the frozen bases in the
# formula's own environment, which IS serialized with the fit. Probed both ways:
# top-level fit -> FAIL on reload, frame-built fit -> OK.
#
# ns_cal / ns_ten must still be on the search path when the object is reloaded,
# i.e. hier_fit_lib.R must be sourced there. That is a function definition, not
# a data binding, so it costs nothing to restore.
fit_in_frame <- function(rhs, dat, BS, disp_rhs = NULL, ...) {
  f <- stats::as.formula(rhs, env = environment())
  if (is.null(disp_rhs)) {
    glmmTMB::glmmTMB(f, data = dat, ...)
  } else {
    dform <- stats::as.formula(disp_rhs, env = environment())
    glmmTMB::glmmTMB(f, data = dat, dispformula = dform, ...)
  }
}

# ---- fit reporting ---------------------------------------------------------
fit_health <- function(m, label) {
  cv <- tryCatch(m$fit$convergence, error = function(e) NA)
  gm <- tryCatch(max(abs(m$sdr$gradient.fixed)), error = function(e) NA_real_)
  list(label = label, pdHess = isTRUE(m$sdr$pdHess),
       conv = if (is.na(cv)) NA_integer_ else as.integer(cv),
       max_grad = gm, aic = tryCatch(AIC(m), error = function(e) NA_real_),
       nobs = tryCatch(nobs(m), error = function(e) NA_integer_))
}
# GRAD_TOL 1.0 is the HOUSE bar, not a fresh guess: the paper's own primary sits
# at max|grad| 0.3544 and every quotable arm is under 1.4. An absolute 0.01
# would reject fits this project already treats as converged.
fit_verdict <- function(h, grad_tol = 1.0) {
  bad <- !h$pdHess || !identical(h$conv, 0L) || !is.finite(h$max_grad) || h$max_grad > grad_tol
  msg <- character(0)
  if (!h$pdHess) msg <- c(msg, "pdHess FALSE")
  if (!identical(h$conv, 0L)) msg <- c(msg, sprintf("conv %s", h$conv))
  if (!is.finite(h$max_grad) || h$max_grad > grad_tol)
    msg <- c(msg, sprintf("max|grad| %.4g > %.2g", h$max_grad, grad_tol))
  list(ok = !bad, msg = paste(msg, collapse = "; "))
}
