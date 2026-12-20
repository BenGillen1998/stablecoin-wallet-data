#!/usr/bin/env Rscript
# tp_lib.R -- v31 (Ben, 2026-11-04): the THREE-PART imbalance model's shared core, sourced by tp_boot_worker.R, tp_merge.R and
# test_tp_lib.R. No input/output here. Requires hier_lib.R, hier_fit_lib.R and hier_boot_lib.R to be sourced first.
#   Z0  binomial(logit), 1{I = 0}, all stablecoin-active weeks
#   Z1  binomial(logit), 1{I = 1}, the weeks with I > 0
#   interior part, on the weeks with 0 < I < 1: LN gaussian on logit(I) | B1/B2 beta_family on I (phi single / by category) |
#       G1/G2 Gamma(log) on the odds I/(1-I) (shape single / by category)
# Every part: the primary A3 predictor set, (1 | wallet_episode), optionally the six frozen event indicators EV.
# Per week: P0 = plogis(eta0); p1 = plogis(eta1); P1 = (1-P0) p1; Pm = (1-P0)(1-p1); E[I] = P1 + Pm m(etaI, disp), m = E[I | interior].
# Dispersion, verified by simulation on glmmTMB 1.1.11 (v30, trap #54): exp(fixef(m)$disp) is beta's phi, gaussian's sigma and the
# Gamma's SHAPE. predict(type = "disp") returns 1/sqrt(shape) for a Gamma and is never used here.
suppressMessages({ library(glmmTMB); library(splines) })

# the certified ensemble's 500 draws: 1..500 less the ten whose A1 did not converge, plus their ten replacements (hier_boot_report.txt)
TP_EXCLUDED <- c(26L, 99L, 179L, 210L, 319L, 352L, 371L, 400L, 433L, 442L)
TP_IDS <- c(setdiff(1:500, TP_EXCLUDED), 501:510)
TP_ANALYSIS <- "three_part_bootstrap_20261104_v1"
TP_RHS <- "CAL + TEN + ETHPRICE_z + T6MFF_z + log_amount_c + role"
TP_SPEC <- list(
  Z0 = list(y = "z0", data = "all", fam = function() binomial(), disp = NULL, kind = "binomial"),
  Z1 = list(y = "z1", data = "d1", fam = function() binomial(), disp = NULL, kind = "binomial"),
  LN = list(y = "ly", data = "di", fam = function() gaussian(), disp = NULL, kind = "LN", label = "B: three-part logit-normal"),
  B1 = list(y = "value", data = "di", fam = function() beta_family(link = "logit"), disp = NULL, kind = "beta", label = "A: three-part beta, single phi"),
  B2 = list(y = "value", data = "di", fam = function() beta_family(link = "logit"), disp = "~ role", kind = "beta", label = "A: three-part beta, phi by category"),
  G1 = list(y = "odds", data = "di", fam = function() Gamma(link = "log"), disp = NULL, kind = "gamma", label = "C: three-part Gamma on the odds, single shape"),
  G2 = list(y = "odds", data = "di", fam = function() Gamma(link = "log"), disp = "~ role", kind = "gamma", label = "C: three-part Gamma on the odds, shape by category"))

# the frames: hier_emit's calibration rows at the fixed full-panel centre, with the event matrix, the frozen bases and each part's response
tp_frames <- function(S, keys, eps, centre, EF, BS) {
  d <- asset_long(S, S[, keys, drop = FALSE], "magnitude", eps, centre = centre)
  d <- d[d$asset == "Stablecoin", , drop = FALSE]
  d$EV <- boot_ev_matrix(d$t_num, EF)
  d <- attach_bases(d, BS)
  d$z0 <- as.integer(d$value == 0)
  d1 <- d[d$value > 0, , drop = FALSE]; d1$z1 <- as.integer(d1$value == 1); d1$wallet_episode <- droplevels(d1$wallet_episode)
  di <- d[d$value > 0 & d$value < 1, , drop = FALSE]; di$wallet_episode <- droplevels(di$wallet_episode)
  di$ly <- qlogis(di$value); di$odds <- di$value / (1 - di$value)
  list(all = d, d1 = d1, di = di)
}

tp_formula_rhs <- function(events) paste0(TP_RHS, if (events) " + EV" else "", " + (1 | wallet_episode)")

# the certified retry ladder (direct_bootstrap_worker.R): a fit is accepted at convergence 0, pdHess TRUE, finite max|grad| <= 1;
# a failed fit is retried on the same data with tighter settings, then BFGS; wallets are never redrawn
TP_CONTROLS <- list(
  standard = glmmTMBControl(optCtrl = list(iter.max = 10000, eval.max = 10000), parallel = 1L),
  tight = glmmTMBControl(optCtrl = list(iter.max = 30000, eval.max = 30000, rel.tol = 1e-10, x.tol = 1e-10), parallel = 1L),
  bfgs = glmmTMBControl(optimizer = optim, optArgs = list(method = "BFGS"), optCtrl = list(maxit = 30000, reltol = 1e-10), parallel = 1L))

tp_fit <- function(tag, frames, BS, events) {
  s <- TP_SPEC[[tag]]; dat <- frames[[s$data]]; attempts <- list(); chosen <- NULL
  for (label in names(TP_CONTROLS)) {
    warns <- character(0); t0 <- proc.time()[["elapsed"]]
    m <- tryCatch(withCallingHandlers(
      fit_in_frame(paste(s$y, "~", tp_formula_rhs(events)), dat, BS, disp_rhs = s$disp, family = s$fam(), control = TP_CONTROLS[[label]]),
      warning = function(w) { warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning") }), error = function(e) e)
    secs <- proc.time()[["elapsed"]] - t0
    if (inherits(m, "error")) {
      attempts[[label]] <- list(ok = FALSE, error = conditionMessage(m), warnings = warns, seconds = secs)
    } else {
      h <- fit_health(m, tag); v <- fit_verdict(h)
      attempts[[label]] <- list(ok = v$ok, health = h, message = v$msg, warnings = warns, seconds = secs)
      if (v$ok) { chosen <- m; break }
    }
  }
  list(fit = chosen, attempts = attempts)
}

# what later steps need from a fit, without the fit: every later quantity is a function of this snapshot and the frames
tp_snapshot <- function(m) {
  re <- ranef(m)$cond$wallet_episode
  list(cond = fixef(m)$cond, disp = fixef(m)$disp, re_sd = unname(sqrt(as.matrix(VarCorr(m)$cond$wallet_episode)[1, 1])),
       ranef = stats::setNames(re[["(Intercept)"]], rownames(re)), logLik = as.numeric(logLik(m)), df = attr(logLik(m), "df"),
       health = fit_health(m, "snapshot"))
}

tp_design <- function(d, events) stats::model.matrix(stats::as.formula(paste("~", TP_RHS, if (events) "+ EV" else "")), d)

# the conditional-mode linear predictor; a period the part never saw has u = 0 (as predict(re.form = NULL, allow.new.levels = TRUE))
tp_eta <- function(snap, X, ep) {
  if (!identical(colnames(X), names(snap$cond))) stop("the design's columns are not the fit's coefficients")
  u <- snap$ranef[match(as.character(ep), names(snap$ranef))]; u[is.na(u)] <- 0
  as.numeric(drop(X %*% snap$cond)) + unname(u)
}

tp_disp <- function(snap, spec, d) {
  b <- snap$disp
  if (is.null(spec$disp)) { if (length(b) != 1L) stop("expected one dispersion coefficient"); return(rep(exp(unname(b)), nrow(d))) }
  X <- stats::model.matrix(stats::as.formula(spec$disp), d)
  if (!identical(colnames(X), names(b))) stop("the dispersion design's columns are not the fit's coefficients")
  as.numeric(exp(X %*% b))
}

# ---- the interior part's CDF and mean, by kind
LN_Z <- seq(-8, 8, by = 0.1); LN_W <- dnorm(LN_Z) / sum(dnorm(LN_Z))
ln_mean <- function(eta, sigma) as.numeric(plogis(eta + outer(sigma, LN_Z)) %*% LN_W)
gamma_odds_mean <- function(eta, k) {
  out <- numeric(length(eta))
  for (kk in unique(k)) { i <- which(k == kk); m <- exp(eta[i])
    x <- seq(-60 / (kk + 1), log(60 / kk), length.out = 1201L); dx <- x[2] - x[1]; ex <- exp(x)
    wt <- exp(kk * log(kk) - lgamma(kk) + kk * x - kk * ex) * dx
    O <- outer(m, ex); out[i] <- as.numeric((O / (1 + O)) %*% wt) }
  out
}
tp_interior <- function(kind) switch(kind,
  LN = list(cdf = function(q, eta, disp) pnorm((qlogis(q) - eta) / disp), mean = ln_mean),
  beta = list(cdf = function(q, eta, disp) { mu <- plogis(eta); pbeta(q, mu * disp, (1 - mu) * disp) }, mean = function(eta, disp) plogis(eta)),
  gamma = list(cdf = function(q, eta, disp) pgamma(q / (1 - q), shape = disp, rate = disp / exp(eta)), mean = gamma_odds_mean),
  stop("unknown interior kind: ", kind))

# ---- fitted shares (v30's scoring) and mean I, pooled and by category
tp_shares <- function(eta0, eta1, etaI, disp, kind, v, role, groups) {
  P0 <- plogis(eta0); p1 <- plogis(eta1); P1 <- (1 - P0) * p1; Pm <- (1 - P0) * (1 - p1); int <- v > 0 & v < 1
  ii <- tp_interior(kind); F02 <- ii$cdf(0.02, etaI, disp); F10 <- ii$cdf(0.1, etaI, disp); EI <- P1 + Pm * ii$mean(etaI, disp)
  do.call(rbind, lapply(groups, function(g) { sel <- if (g == "All") rep(TRUE, length(v)) else role == g; i <- sel & int
    data.frame(category = g, weeks = sum(sel), I0 = mean(P0[sel]), I_lt_0.02 = mean((P0 + Pm * F02)[sel]), I_lt_0.1 = mean((P0 + Pm * F10)[sel]), I1 = mean(P1[sel]), mean_I = mean(EI[sel]),
               interior_weeks = sum(i), interior_lt_0.1 = mean(F10[i]), interior_lt_0.02 = mean(F02[i]),
               obs_I0 = mean(v[sel] == 0), obs_I_lt_0.02 = mean(v[sel] < 0.02), obs_I_lt_0.1 = mean(v[sel] < 0.1), obs_I1 = mean(v[sel] == 1), obs_mean_I = mean(v[sel]),
               obs_interior_lt_0.1 = mean(v[i] < 0.1), obs_interior_lt_0.02 = mean(v[i] < 0.02), stringsAsFactors = FALSE) }))
}

# one code path for the point step and every replicate. base and event: list(Z0, Z1, INT) of snapshots, or NULL if that block failed
tp_quantities <- function(fam, base, event, fr, dF, groups) {
  d <- fr$all; spec <- TP_SPEC[[fam]]; out <- list()
  etas <- function(parts, ev) { Xd <- tp_design(d, ev); lapply(parts, function(s) tp_eta(s, Xd, d$wallet_episode)) }
  if (!is.null(base)) { e <- etas(base, FALSE)
    out$shares <- tp_shares(e$Z0, e$Z1, e$INT, tp_disp(base$INT, spec, d), spec$kind, d$value, as.character(d$role), groups) }
  if (!is.null(event)) { e <- etas(event, TRUE)
    out$contrasts <- tp_event_contrasts(event, dF, d$EV, e$Z0, e$Z1, e$INT, tp_disp(event$INT, spec, d), spec$kind) }
  out
}

# the snapshot must rebuild the fit's own linear predictor (the direct run's per-replicate check)
tp_check_eta <- function(m, snap, dat, events) {
  gap <- max(abs(tp_eta(snap, tp_design(dat, events), dat$wallet_episode) - as.numeric(predict(m, type = "link"))))
  if (!is.finite(gap) || gap > 1e-8) stop(sprintf("the snapshot does not rebuild the fit's linear predictor: gap %.3g", gap))
  gap
}

# counts per category and per event window: separation is read from these, never from a coefficient's size
tp_cells <- function(d) {
  cell <- ifelse(d$value == 0, "I0", ifelse(d$value == 1, "I1", "interior"))
  list(role = unclass(table(as.character(d$role), factor(cell, c("I0", "I1", "interior")))),
       event = t(vapply(colnames(d$EV), function(e) { k <- d$EV[, e] == 1; c(I0 = sum(cell[k] == "I0"), I1 = sum(cell[k] == "I1"), interior = sum(cell[k] == "interior")) }, numeric(3))))
}

# ---- E[I] and the twelve response-scale event contrasts
tp_mean_I <- function(eta0, eta1, etaI, disp, kind) {
  P0 <- plogis(eta0); p1 <- plogis(eta1)
  (1 - P0) * (p1 + (1 - p1) * tp_interior(kind)$mean(etaI, disp))
}
# parts: list(Z0 =, Z1 =, INT =) of event-fit snapshots; dF: named log total-flow shifts by event id; EV: the rows' event matrix.
# Fixed flow: each part's own event coefficient comes off. Scaled: each part's theta also carries its own log_amount_c slope x dF,
# the three-part analogue of theta_scaled = delta_I + lambda delta_F. Within a contrast both sides share rows, modes and dispersion.
tp_event_contrasts <- function(parts, dF, EV, eta0, eta1, etaI, disp, kind, ids = colnames(EV)) {
  coef_at <- function(b, nm) { if (sum(names(b) == nm) != 1L || !is.finite(b[[nm]])) stop("missing or nonfinite coefficient ", nm); b[[nm]] }
  do.call(rbind, lapply(ids, function(e) { rows <- EV[, e] == 1; if (!any(rows)) stop("no rows in event ", e)
    d <- vapply(parts, function(p) coef_at(p$cond, paste0("EV", e)), 0); lam <- vapply(parts, function(p) coef_at(p$cond, "log_amount_c"), 0)
    f <- coef_at(dF, e); mu1 <- tp_mean_I(eta0[rows], eta1[rows], etaI[rows], disp[rows], kind)
    do.call(rbind, lapply(c("fixed_gross_flow", "gross_flow_scaled"), function(k) { th <- if (k == "fixed_gross_flow") d else d + lam * f
      mu0 <- tp_mean_I(eta0[rows] - th[["Z0"]], eta1[rows] - th[["Z1"]], etaI[rows] - th[["INT"]], disp[rows], kind)
      data.frame(contrast_id = paste(e, k, sep = "::"), event = e, contrast = k, n_event_active_wallet_weeks = sum(rows), delta_F = f,
                 delta_Z0 = d[["Z0"]], delta_Z1 = d[["Z1"]], delta_INT = d[["INT"]], lambda_Z0 = lam[["Z0"]], lambda_Z1 = lam[["Z1"]], lambda_INT = lam[["INT"]],
                 mean_I_event = mean(mu1), mean_I_comparator = mean(mu0), mean_I_change_hat = mean(mu1 - mu0), stringsAsFactors = FALSE) })) }))
}

# ---- sup-t, as hier_boot_merge.R computes it: estimate +/- c x bootstrap SD, c = the 0.95 quantile of the largest |draw - estimate| / SD
# across the family in each replicate; the Monte Carlo error of c is seeded from the band's name
tp_sup_t <- function(M, hat, name, alpha = 0.05, mc_r = 2000L, mc_seed = 20260916L) {
  if (nrow(M) != length(hat)) stop("M has one row per quantity, one column per replicate")
  sdv <- apply(M, 1L, sd); if (any(!is.finite(sdv) | sdv <= 0)) stop("a quantity has no bootstrap spread: ", name)
  Z <- abs(M - hat) / sdv; mx <- apply(Z, 2L, max); n <- length(mx)
  cj <- unname(stats::quantile(mx, 1 - alpha))
  cp <- utf8ToInt(name); had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  if (had) old <- get(".Random.seed", envir = globalenv(), inherits = FALSE)
  set.seed(as.integer((mc_seed + sum(cp * seq_along(cp))) %% .Machine$integer.max))
  rs <- vapply(seq_len(mc_r), function(i) unname(stats::quantile(mx[sample.int(n, n, replace = TRUE)], 1 - alpha)), 0)
  if (had) assign(".Random.seed", old, envir = globalenv()) else rm(".Random.seed", envir = globalenv())
  list(c = cj, mcse = sd(rs), sd = sdv, lo = hat - cj * sdv, hi = hat + cj * sdv, n = n)
}
