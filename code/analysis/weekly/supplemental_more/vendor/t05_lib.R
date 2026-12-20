# t05_lib.R -- reviewer task 5: ordered-beta counterparts of tp_lib.R, marginal (period-effect integrated) response quantities, calibration cells, standardised
# category contrasts, and the period posterior used for held-out prediction. Sourced after hier_lib.R, hier_fit_lib.R, hier_boot_lib.R, event_windows.R, tp_lib.R.
T5_SEED <- 20261106L
year_of <- function(t_num) as.integer(format(as.Date("2020-01-06") + 7 * (t_num - 1), "%Y"))
T5_GROUPS <- c("Unidentified", "Bridge", "Centralized exchange", "DeFi protocol", "Market maker", "Other (labeled)")
T5_Q <- 0.1

# ---- ordered beta
ob_fit <- function(dat, BS) {
  attempts <- list(); chosen <- NULL
  for (label in names(TP_CONTROLS)) { warns <- character(0); t0 <- proc.time()[["elapsed"]]
    m <- tryCatch(withCallingHandlers(fit_in_frame(paste("value ~", tp_formula_rhs(FALSE)), dat, BS, family = ordbeta(link = "logit"), control = TP_CONTROLS[[label]]),
      warning = function(w) { warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning") }), error = function(e) e)
    secs <- proc.time()[["elapsed"]] - t0
    if (inherits(m, "error")) { attempts[[label]] <- list(ok = FALSE, error = conditionMessage(m), warnings = warns, seconds = secs) } else {
      h <- fit_health(m, "OB"); v <- fit_verdict(h); attempts[[label]] <- list(ok = v$ok, health = h, message = v$msg, warnings = warns, seconds = secs); if (v$ok) { chosen <- m; break } } }
  list(fit = chosen, attempts = attempts)
}
ob_snapshot <- function(m) { re <- ranef(m)$cond$wallet_episode; p <- ordbeta_parts(m)
  list(cond = fixef(m)$cond, psi = p$psi, phi = p$phi, re_sd = unname(sqrt(as.matrix(VarCorr(m)$cond$wallet_episode)[1, 1])), ranef = stats::setNames(re[["(Intercept)"]], rownames(re)),
       logLik = as.numeric(logLik(m)), df = attr(logLik(m), "df"), health = fit_health(m, "snapshot")) }
# conditional on eta (period effect already inside it)
ob_row <- function(eta, psi, phi) { a <- plogis(eta - psi[1]); b <- plogis(eta - psi[2]); mu <- plogis(eta); list(P0 = 1 - a, P1 = b, Pm = pmax(a - b, 0), mu = mu, a = a, b = b) }
ob_mean <- function(eta, psi, phi) { r <- ob_row(eta, psi, phi); r$P1 + r$Pm * r$mu }
ob_lt <- function(eta, psi, phi, q = T5_Q) { r <- ob_row(eta, psi, phi); r$P0 + r$Pm * pbeta(q, r$mu * phi, (1 - r$mu) * phi) }

# ---- marginal curves: a fine table in eta, integrated over N(0, sd^2) by a fixed grid, read back by a monotone spline
marg_tab <- function(fun, sd, by_eta = 0.1, n_u = 321L) {
  z <- seq(-8, 8, length.out = n_u); w <- dnorm(z); w <- w / sum(w); u <- z * sd
  lim <- 8 * sd + 40; eg <- seq(-lim, lim, by = by_eta)
  v <- vapply(eg, function(e) sum(w * fun(e + u)), 0)
  splinefun(eg, v, method = "monoH.FC")
}
# tables an entire draw needs: logistic-normal for Z0 and Z1, the logit-normal interior in closed form plus a table, the ordered beta's curves
tp_marg <- function(base) {
  sd0 <- base$Z0$re_sd; sd1 <- base$Z1$re_sd; sdI <- base$INT$re_sd; sig <- exp(unname(base$INT$disp)); tot <- sqrt(sig^2 + sdI^2)
  L0 <- marg_tab(plogis, sd0); L1 <- marg_tab(plogis, sd1)
  mt <- local({ eg <- seq(-60, 60, by = 0.1); v <- ln_mean(eg, rep(tot, length(eg))); splinefun(eg, v, method = "monoH.FC") })
  list(P0 = L0, p1 = L1, m = function(e) mt(pmax(pmin(e, 60), -60)), F = function(e, q = T5_Q) pnorm((qlogis(q) - e) / tot), tot = tot, sig = sig)
}
ob_marg <- function(s) { psi <- s$psi; phi <- s$phi; sd <- s$re_sd
  list(P0 = marg_tab(function(e) 1 - plogis(e - psi[1]), sd), P1 = marg_tab(function(e) plogis(e - psi[2]), sd), E = marg_tab(function(e) ob_mean(e, psi, phi), sd), lt = marg_tab(function(e) ob_lt(e, psi, phi), sd)) }
# the four response quantities per week
tp_resp_mode <- function(e0, e1, eI, sig) { P0 <- plogis(e0); p1 <- plogis(e1); Pm <- (1 - P0) * (1 - p1); list(E = (1 - P0) * p1 + Pm * ln_mean(eI, rep(sig, length(eI))), lt = P0 + Pm * pnorm((qlogis(T5_Q) - eI) / sig), P0 = P0, P1 = (1 - P0) * p1) }
tp_resp_marg <- function(e0, e1, eI, T) { P0 <- T$P0(e0); p1 <- T$p1(e1); Pm <- (1 - P0) * (1 - p1); list(E = (1 - P0) * p1 + Pm * T$m(eI), lt = P0 + Pm * T$F(eI), P0 = P0, P1 = (1 - P0) * p1) }
ob_resp_mode <- function(eta, s) { r <- ob_row(eta, s$psi, s$phi); list(E = r$P1 + r$Pm * r$mu, lt = r$P0 + r$Pm * pbeta(T5_Q, r$mu * s$phi, (1 - r$mu) * s$phi), P0 = r$P0, P1 = r$P1) }
ob_resp_marg <- function(eta, T) list(E = T$E(eta), lt = T$lt(eta), P0 = T$P0(eta), P1 = T$P1(eta))

# ---- calibration cells. cuts: decile cut points of log F from the observed panel, fixed across draws
t5_cells <- function(d, cuts) {
  dec <- findInterval(d$log_amount, cuts, rightmost.closed = TRUE) + 1L; dec <- pmin(pmax(dec, 1L), 10L)
  L <- list(all = rep("All", nrow(d)), category = paste0("category:", as.character(d$role)), flow = sprintf("flow_decile:%02d", dec), year = paste0("year:", year_of(d$t_num)))
  ev <- rep(NA_character_, nrow(d)); for (e in colnames(d$EV)) ev[d$EV[, e] == 1] <- paste0("event:", e); L$event <- ev; L
}
# M: a numeric matrix with one column per quantity, rows aligned with the weeks. Returns means by cell with the count
t5_cell_means <- function(M, cells) { do.call(rbind, lapply(names(cells), function(k) { g <- cells[[k]]; ok <- !is.na(g); s <- rowsum(M[ok, , drop = FALSE], g[ok], reorder = TRUE); n <- as.numeric(table(g[ok])[rownames(s)])
  data.frame(cell = rownames(s), n = n, s / n, row.names = NULL, check.names = FALSE, stringsAsFactors = FALSE) })) }

# ---- standardised category contrasts: mean of Y with category set to g, minus with category set to Unidentified, other predictors as observed
# parts_fix: the fixed-effect predictor per part with the category term removed; alpha: the part's category coefficients with Unidentified = 0
role_coef <- function(cond, groups = T5_GROUPS) { a <- stats::setNames(numeric(length(groups)), groups); for (g in setdiff(groups, "Unidentified")) a[[g]] <- cond[[paste0("role", g)]]; a }
tp_std <- function(d, base, T) {
  X <- tp_design(d, FALSE); fix <- function(s) { a <- role_coef(s$cond); as.numeric(X %*% s$cond) - a[as.character(d$role)] }; a0 <- role_coef(base$Z0$cond); a1 <- role_coef(base$Z1$cond); aI <- role_coef(base$INT$cond)
  f0 <- fix(base$Z0); f1 <- fix(base$Z1); fI <- fix(base$INT); sig <- T$sig
  do.call(rbind, lapply(T5_GROUPS, function(g) { rm <- tp_resp_marg(f0 + a0[[g]], f1 + a1[[g]], fI + aI[[g]], T); r0 <- tp_resp_mode(f0 + a0[[g]], f1 + a1[[g]], fI + aI[[g]], sig)
    data.frame(category = g, E_marg = mean(rm$E), lt_marg = mean(rm$lt), P0_marg = mean(rm$P0), P1_marg = mean(rm$P1), E_u0 = mean(r0$E), lt_u0 = mean(r0$lt), P0_u0 = mean(r0$P0), P1_u0 = mean(r0$P1), stringsAsFactors = FALSE) }))
}
ob_std <- function(d, s, T) {
  X <- tp_design(d, FALSE); a <- role_coef(s$cond); f <- as.numeric(X %*% s$cond) - a[as.character(d$role)]
  do.call(rbind, lapply(T5_GROUPS, function(g) { rm <- ob_resp_marg(f + a[[g]], T); r0 <- ob_resp_mode(f + a[[g]], s)
    data.frame(category = g, E_marg = mean(rm$E), lt_marg = mean(rm$lt), P0_marg = mean(rm$P0), P1_marg = mean(rm$P1), E_u0 = mean(r0$E), lt_u0 = mean(r0$lt), P0_u0 = mean(r0$P0), P1_u0 = mean(r0$P1), stringsAsFactors = FALSE) }))
}

# ---- one draw or the observed panel: everything the merge needs, from snapshots
t5_quantities <- function(d, base, ob, cuts) {
  X <- tp_design(d, FALSE); ep <- d$wallet_episode
  e0 <- tp_eta(base$Z0, X, ep); e1 <- tp_eta(base$Z1, X, ep); eI <- tp_eta(base$INT, X, ep); eO <- tp_eta(ob, X, ep)
  f0 <- as.numeric(X %*% base$Z0$cond); f1 <- as.numeric(X %*% base$Z1$cond); fI <- as.numeric(X %*% base$INT$cond); fO <- as.numeric(X %*% ob$cond)
  T1 <- tp_marg(base); T2 <- ob_marg(ob)
  tm <- tp_resp_mode(e0, e1, eI, T1$sig); om <- ob_resp_mode(eO, ob); tg <- tp_resp_marg(f0, f1, fI, T1); og <- ob_resp_marg(fO, T2); v <- d$value
  M <- cbind(obs_E = v, obs_lt = as.numeric(v < T5_Q), obs_P0 = as.numeric(v == 0), obs_P1 = as.numeric(v == 1),
             tp_mode_E = tm$E, tp_mode_lt = tm$lt, tp_mode_P0 = tm$P0, tp_mode_P1 = tm$P1, ob_mode_E = om$E, ob_mode_lt = om$lt, ob_mode_P0 = om$P0, ob_mode_P1 = om$P1,
             tp_marg_E = tg$E, tp_marg_lt = tg$lt, tp_marg_P0 = tg$P0, tp_marg_P1 = tg$P1, ob_marg_E = og$E, ob_marg_lt = og$lt, ob_marg_P0 = og$P0, ob_marg_P1 = og$P1)
  list(cal = t5_cell_means(M, t5_cells(d, cuts)), std_tp = tp_std(d, base, T1), std_ob = ob_std(d, ob, T2))
}

# ---- the period posterior on a grid, at fixed parameters, and the predictive quantities. A part's prior is N(0, sd^2)
t5_grid <- function(sd, step) { J <- ceiling(12 * sd / step) + 1L; u <- seq(-6 * sd, 6 * sd, length.out = J); list(u = u, lw = dnorm(u, 0, sd, log = TRUE) + log(u[2] - u[1])) }
lse <- function(x) { m <- max(x); m + log(sum(exp(x - m))) }
ll_bin <- function(eta, y, u) { M <- outer(eta, u, "+"); plogis((2 * y - 1) * M, log.p = TRUE) }
ll_gau <- function(eta, y, u, sig) { M <- outer(eta, u, "+"); dnorm(y, M, sig, log = TRUE) }
ll_ob <- function(eta, y, u, psi, phi) { M <- outer(eta, u, "+"); a <- plogis(M - psi[1]); b <- plogis(M - psi[2]); out <- matrix(0, nrow(M), ncol(M)); z <- y == 0; o <- y == 1; i <- !z & !o
  if (any(z)) out[z, ] <- plogis(M[z, , drop = FALSE] - psi[1], lower.tail = FALSE, log.p = TRUE)
  if (any(o)) out[o, ] <- log(b[o, , drop = FALSE])
  if (any(i)) { mu <- plogis(M[i, , drop = FALSE]); yy <- matrix(y[i], sum(i), ncol(M)); out[i, ] <- log(pmax(a[i, , drop = FALSE] - b[i, , drop = FALSE], 1e-300)) + dbeta(yy, mu * phi, (1 - mu) * phi, log = TRUE) }
  out }
t5_posterior <- function(ll_tr, g) { lp <- g$lw + (if (is.null(ll_tr) || !nrow(ll_tr)) 0 else colSums(ll_tr)); W <- exp(lp - max(lp)); W <- W / sum(W); list(W = W, marg = lse(lp), mode = g$u[which.max(lp)]) }
