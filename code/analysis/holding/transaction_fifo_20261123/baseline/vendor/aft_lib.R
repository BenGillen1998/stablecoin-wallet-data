#!/usr/bin/env Rscript
# ============================================================
# aft_lib.R -- testable core of TASK C (2026-09-21): the holding-time AFT fitted
# from aft_aggregate.R's sufficient statistics. test_aft_lib.R checks every
# function here against survreg / brute force on planted data.
#
# THE MODEL (spec of 2026-09-08, C2, and 2026-09-21, item 2):
#   log T+ = x'beta + sigma W,  x = role (ref Unidentified) + token (ref = the
#   largest by fit dollars) + ns(inflow_week, 4); W standard normal (primary),
#   extreme-value (Weibull) or logistic (log-logistic) for the sensitivity
#   families; dollar weights; still-held pieces right-censored at the window end.
#   T+ is the holding time of a piece that survives its arrival block.
#
# THE LIKELIHOOD FROM SUFFICIENT STATISTICS. For the exited pieces of one cell
# (one x), with y = log hours and weights w,
#   sum_i w_i log phi((y_i - mu)/sigma) - W log sigma
#     = -W tau - (S2 - 2 mu S1 + mu^2 W) e^{-2 tau} / 2        (tau = log sigma)
# up to a constant, where W = sum w, S1 = sum w y, S2 = sum w y^2. So the exact
# weighted lognormal likelihood of the exits needs only three sums per cell.
# Censored pieces add sum_r V_r log(1 - Phi((y_r - mu_r)/sigma)) over 0.1% bins.
# Weights enter NORMALISED TO SUM 1 inside the optimiser (a weighted MLE does
# not depend on the weights' scale; this keeps the objective O(1) for the
# convergence tests) and the log-likelihood is reported on the mean-1-per-piece
# scale the 2026-09-08 spec used ("weights = piece dollars (normalized)").
#
# SPLINE KNOTS ARE FIXED from the full sample -- the piece-level quantiles of
# inflow_week that ns(inflow_week, 4) would have chosen on the raw pieces -- so
# every bootstrap replicate fits the SAME model and the calendar curve has one
# meaning across replicates.
# ============================================================
suppressMessages({ library(survival); library(splines) })

HEADLINE_H <- c(`1h` = 1, `1d` = 24, `1w` = 168)
H_SEC <- c(60, 300, 900, 1800, 3600, 7200, 10800, 21600, 43200, 86400, 172800, 259200,
           604800, 1209600, 2592000, 5184000, 7776000, 15552000, 31536000)
REF_ROLE <- "Unidentified"

# ---- type-7 quantiles of a vector given as distinct values and their counts ----
quantile_counts <- function(x, n, probs) {
  keep <- n > 0; x <- x[keep]; n <- n[keep]
  o <- order(x); x <- x[o]; cn <- cumsum(n[o]); N <- cn[length(cn)]
  os <- function(k) x[findInterval(k - 1, cn) + 1L]          # k-th order statistic
  vapply(probs, function(p) {
    h <- (N - 1) * p + 1; lo <- floor(h)
    os(lo) + (h - lo) * (os(min(lo + 1, N)) - os(lo)) }, 0)
}
# the knots ns(x, df) would choose on the expanded vector
spline_knots <- function(x, n, df) {
  list(df = df, knots = quantile_counts(x, n, seq_len(df - 1) / df), boundary = range(x[n > 0]))
}

# ---- the design, one row per covariate cell --------------------------------
# cells: data.frame(role, token, week). interaction = TRUE adds, for every
# non-reference role, that role times an ns(week, 3) basis: the role-by-calendar
# 3-df deviation.
cell_design <- function(cells, roles, tokens, sp4, sp3 = NULL, interaction = FALSE) {
  stopifnot(roles[1] == REF_ROLE)
  R <- factor(cells$role, levels = roles); Tk <- factor(cells$token, levels = tokens)
  if (anyNA(R)) stop("cell_design: role(s) outside the levels: ", paste(unique(cells$role[is.na(R)]), collapse = ", "))
  if (anyNA(Tk)) stop("cell_design: token(s) outside the levels: ", paste(unique(cells$token[is.na(Tk)]), collapse = ", "))
  XR <- vapply(roles[-1], function(g) as.numeric(R == g), numeric(nrow(cells)))
  XT <- vapply(tokens[-1], function(k) as.numeric(Tk == k), numeric(nrow(cells)))
  if (nrow(cells) == 1L) { XR <- matrix(XR, 1); XT <- matrix(XT, 1) }
  colnames(XR) <- paste0("role:", roles[-1]); colnames(XT) <- paste0("token:", tokens[-1])
  B4 <- ns(cells$week, knots = sp4$knots, Boundary.knots = sp4$boundary)
  B4 <- matrix(as.numeric(B4), nrow(cells)); colnames(B4) <- paste0("ns4_", seq_len(ncol(B4)))
  X <- cbind(`(Intercept)` = 1, XR, XT, B4)
  if (interaction) {
    B3 <- ns(cells$week, knots = sp3$knots, Boundary.knots = sp3$boundary)
    B3 <- matrix(as.numeric(B3), nrow(cells))
    XI <- do.call(cbind, lapply(roles[-1], function(g) {
      m <- B3 * as.numeric(R == g); colnames(m) <- paste0("role:", g, "|ns3_", seq_len(ncol(B3))); m }))
    X <- cbind(X, XI)
  }
  X
}

# ---- the three families on the log-time scale ------------------------------
# F(h | lp, sigma) for survreg's parameterisations; checked against psurvreg in tests
cdf_family <- function(h, lp, sigma, dist) {
  z <- (log(h) - lp) / sigma
  switch(dist, lognormal = pnorm(z), weibull = -expm1(-exp(z)), loglogistic = plogis(z),
         stop("unknown family ", dist))
}
median_family <- function(lp, sigma, dist)
  switch(dist, lognormal = exp(lp), loglogistic = exp(lp), weibull = exp(lp + sigma * log(log(2))),
         stop("unknown family ", dist))

# ---- the lognormal log-likelihood, gradient and Hessian --------------------
# theta = (beta, tau = log sigma). Every exit row and every censored bin shares
# its design row with its CELL, so the sums over rows are collapsed to cells
# before any matrix work: X'diag(v)X over 500k censored bins becomes X'diag(a)X
# over ~19k cells with a = the bins' v summed by cell. Exact, and it is what
# makes 1,000 replicate fits cheap.
# D (make_D): X (cells x p), ie / ic (cell of each exit row / censored bin),
# W, S1, S2 (exit rows), yc, V (censored bins), weights normalised to sum 1.
mills <- function(z) exp(dnorm(z, log = TRUE) - pnorm(z, lower.tail = FALSE, log.p = TRUE))
make_D <- function(X, ie, W, S1, S2, ic = integer(0), yc = numeric(0), V = numeric(0), normalise = TRUE) {
  tot <- if (normalise) sum(W) + sum(V) else 1
  list(X = X, ie = ie, ic = ic, uie = sort(unique(ie)), uic = sort(unique(ic)),
       W = W / tot, S1 = S1 / tot, S2 = S2 / tot, V = V / tot, yc = yc)
}
cell_sum <- function(D, v, which) {          # v summed into a cells-long vector
  a <- numeric(nrow(D$X))
  if (which == "e") a[D$uie] <- rowsum(v, D$ie, reorder = TRUE)[, 1]
  else if (length(v)) a[D$uic] <- rowsum(v, D$ic, reorder = TRUE)[, 1]
  a
}
ll_parts <- function(theta, D, what = c("f", "g", "h")) {
  p <- ncol(D$X); beta <- theta[seq_len(p)]; tau <- theta[p + 1L]
  s2i <- exp(-2 * tau); si <- exp(-tau)
  mc <- drop(D$X %*% beta)
  mu <- mc[D$ie]; r1 <- D$S1 - mu * D$W
  Q <- D$S2 - 2 * mu * D$S1 + mu^2 * D$W
  out <- list()
  hasc <- length(D$V) > 0L
  if (hasc) { z <- (D$yc - mc[D$ic]) * si; lam <- mills(z) }
  if ("f" %in% what)
    out$f <- sum(-D$W * tau - 0.5 * Q * s2i) +
      (if (hasc) sum(D$V * pnorm(z, lower.tail = FALSE, log.p = TRUE)) else 0)
  if (any(c("g", "h") %in% what)) ar1 <- cell_sum(D, r1, "e")
  if ("g" %in% what) {
    gb <- s2i * drop(crossprod(D$X, ar1)); gt <- sum(-D$W + Q * s2i)
    if (hasc) { gb <- gb + si * drop(crossprod(D$X, cell_sum(D, D$V * lam, "c"))); gt <- gt + sum(D$V * lam * z) }
    out$g <- c(gb, gt)
  }
  if ("h" %in% what) {
    a <- s2i * cell_sum(D, D$W, "e")
    Hbt <- -2 * s2i * drop(crossprod(D$X, ar1))
    Htt <- -2 * sum(Q) * s2i
    if (hasc) {
      k1 <- D$V * lam * (lam - z); k2 <- D$V * lam * (z * (lam - z) + 1)
      a <- a + s2i * cell_sum(D, k1, "c")
      Hbt <- Hbt - si * drop(crossprod(D$X, cell_sum(D, k2, "c")))
      Htt <- Htt - sum(z * k2)
    }
    Hbb <- -crossprod(D$X, D$X * a)
    out$h <- rbind(cbind(Hbb, Hbt), c(Hbt, Htt))
  }
  out
}

# ---- fit ---------------------------------------------------------------------
# Columns carrying no weight in THIS data (a token absent from a bootstrap
# replicate) are dropped and returned as NA: the likelihood does not depend on
# them. Start: weighted least squares on the exits, sigma from their residuals.
# Converged = nlminb code 0, max |gradient| < 1e-6 on the normalised scale, and
# a negative-definite Hessian. Anything else is a FAILED fit, reported as such.
# ---- which columns the data can identify ------------------------------------------
# Three ways a column of the cell design can fail to be estimable in a given sample
# (the full sample, a bootstrap replicate, gate B's wallet subsample):
#   absent          no pieces at all in the cells it covers -> dropped, coefficient NA
#   censored-only   still-held pieces but no exits: the censored likelihood rises
#                   without bound as that coefficient grows, so the MLE is +Inf. The
#                   column is dropped AND the censored bins in the cells it covers are
#                   set aside (their dollars are reported), which is the same as
#                   leaving those cells out of the sample
#   aliased         a linear combination of the others in THIS sample (e.g. one wallet
#                   is the only holder of a token and the only member of its role) ->
#                   dropped by a pivoted QR of the weighted design, as lm() does
# On the full sample none of these should fire; the report prints what did.
#   negligible      exit dollars under min_share (1e-10) of all exit dollars: treated as
#                   absent. survreg's own singularity test (Cholesky pivots relative to the
#                   largest, toler.chol 1e-10) drops such a column, so this keeps the two
#                   fits parameterised alike (job 12216204: gate B's survreg left one NA)
screen_design <- function(X, ew, cw, tol = 1e-7, min_share = 1e-10) {
  colE <- colSums(abs(X) * ew); colC <- colSums(abs(X) * cw)
  colE[colE < min_share * sum(ew)] <- 0
  cens_only <- colE == 0 & colC > 0
  drop_cells <- if (any(cens_only)) which(rowSums(abs(X[, cens_only, drop = FALSE])) > 0) else integer(0)
  cw2 <- cw; cw2[drop_cells] <- 0
  keep <- colE > 0
  used <- which(ew + cw2 > 0)
  aliased <- character(0)
  if (length(used) && sum(keep)) {
    Xu <- X[used, keep, drop = FALSE] * sqrt(ew + cw2)[used]
    q <- qr(Xu, tol = tol)
    if (q$rank < ncol(Xu)) {
      ai <- which(keep)[q$pivot[(q$rank + 1L):ncol(Xu)]]
      aliased <- colnames(X)[ai]; keep[ai] <- FALSE
    }
  }
  list(keep = keep, drop_cells = drop_cells, cens_only = colnames(X)[cens_only], aliased = aliased,
       censored_set_aside = sum(cw[drop_cells]))
}

fit_lognormal_ss <- function(X, ie, W, S1, S2, ic = integer(0), yc = numeric(0), V = numeric(0), start = NULL) {
  D <- make_D(X, ie, W, S1, S2, ic, yc, V)
  sc <- screen_design(X, cell_sum(D, D$W, "e"), cell_sum(D, D$V, "c"))
  if (length(sc$drop_cells)) {
    k <- !(D$ic %in% sc$drop_cells)
    D$ic <- D$ic[k]; D$yc <- D$yc[k]; D$V <- D$V[k]; D$uic <- sort(unique(D$ic))
  }
  keep <- sc$keep
  D$X <- X[, keep, drop = FALSE]
  p <- sum(keep)
  if (is.null(start)) {
    # weighted least squares on the exits, lightly ridged: a column whose exits are few
    # must not stop the fit before the likelihood (which includes the censored bins) runs
    A <- crossprod(D$X, D$X * cell_sum(D, D$W, "e"))
    A <- A + diag(1e-10 * max(1, max(abs(diag(A)))), nrow(A))
    b0 <- tryCatch(solve(A, drop(crossprod(D$X, cell_sum(D, D$S1, "e")))), error = function(e) NULL)
    if (is.null(b0)) return(list(ok = FALSE, why = "singular exit design", coef = setNames(rep(NA_real_, ncol(X)), colnames(X)),
                                 screen = sc, dropped = colnames(X)[!keep]))
    mu <- drop(D$X %*% b0)[D$ie]
    s0 <- sqrt(max(sum(D$S2 - 2 * mu * D$S1 + mu^2 * D$W) / sum(D$W), 1e-6))
    start <- c(b0, log(s0))
  } else start <- start[c(keep, TRUE)]
  fn <- function(th) -ll_parts(th, D, "f")$f
  gr <- function(th) -ll_parts(th, D, "g")$g
  he <- function(th) -ll_parts(th, D, "h")$h
  o <- tryCatch(nlminb(start, fn, gr, he, control = list(eval.max = 400, iter.max = 300)),
                error = function(e) list(convergence = 99, message = conditionMessage(e), par = start))
  th <- o$par
  # polish: a few full Newton steps from nlminb's answer, kept only if they raise
  # the likelihood -- so the gradient test below is about the optimum, not about
  # where nlminb's relative tolerance happened to stop
  for (k in 1:5) {
    g0 <- tryCatch(gr(th), error = function(e) NULL); if (is.null(g0) || max(abs(g0)) < 1e-10) break
    st <- tryCatch(solve(he(th), g0), error = function(e) NULL); if (is.null(st)) break
    th1 <- th - st; if (is.finite(fn(th1)) && fn(th1) <= fn(th)) th <- th1 else break
  }
  g <- tryCatch(gr(th), error = function(e) rep(NA_real_, length(th)))
  H <- tryCatch(-he(th), error = function(e) NULL)
  nd <- !is.null(H) && all(is.finite(H)) && !inherits(tryCatch(chol(-H), error = function(e) e), "error")
  ok <- isTRUE(o$convergence == 0) && all(is.finite(th)) && all(is.finite(g)) && max(abs(g)) < 1e-6 && nd
  coef <- setNames(rep(NA_real_, ncol(X)), colnames(X)); coef[keep] <- th[seq_len(p)]
  list(ok = ok, why = if (ok) "" else sprintf("nlminb %s: %s | max|g| %.2g | negdef %s", o$convergence,
                                              o$message %||% "", max(abs(g)), nd),
       coef = coef, sigma = exp(th[p + 1L]), ll_norm = -fn(th), iterations = o$iterations %||% NA,
       dropped = colnames(X)[!keep], max_grad = max(abs(g)), screen = sc)
}
`%||%` <- function(a, b) if (is.null(a)) b else a

# ---- the replicate structure -------------------------------------------------
# E: agg_exit rows; C: agg_cens rows; wy: agg_wallet_year rows; roles: named
# vector wallet -> role. Everything the bootstrap re-weights is indexed here
# once; a replicate is then a multiplicity vector m over WALLETS.
build_ss <- function(E, C, wy, roles, cbin_width, role_levels = NULL, token_levels = NULL,
                     sp4 = NULL, sp3 = NULL) {
  rw <- function(w) { r <- unname(roles[w]); r[is.na(r)] <- REF_ROLE; r }
  E$role <- rw(E$wallet); C$role <- rw(C$wallet)
  if (is.null(token_levels)) {
    td <- tapply(c(E$W, C$V), c(E$symbol, C$symbol), sum)
    token_levels <- names(sort(td[td > 0], decreasing = TRUE))
  }
  if (is.null(role_levels)) role_levels <- c(REF_ROLE, sort(setdiff(unique(c(E$role, C$role)), REF_ROLE)))
  if (is.null(sp4) || is.null(sp3)) {
    wk <- rbind(data.frame(week = E$week, n = E$n), data.frame(week = C$week, n = C$n))
    wn <- tapply(wk$n, wk$week, sum)
    sp4 <- spline_knots(as.numeric(names(wn)), as.numeric(wn), 4)
    sp3 <- spline_knots(as.numeric(names(wn)), as.numeric(wn), 3)
  }
  key <- function(d) paste(d$role, d$symbol, d$week, sep = "\r")
  cells <- unique(rbind(E[, c("role", "symbol", "week")], C[, c("role", "symbol", "week")]))
  cells <- cells[order(cells$role, cells$symbol, cells$week), , drop = FALSE]
  names(cells)[names(cells) == "symbol"] <- "token"
  ck <- paste(cells$role, cells$token, cells$week, sep = "\r")
  E$cell <- match(key(E), ck); C$cell <- match(key(C), ck)
  cc <- unique(data.frame(cell = C$cell, cbin = C$cbin))
  C$ccell <- match(paste(C$cell, C$cbin), paste(cc$cell, cc$cbin))
  wy$wallet <- as.character(wy$wallet)
  z0 <- function(x) ifelse(is.na(x), 0, x)
  num_cols <- paste0("num_", H_SEC)
  # the resampling population: every wallet with in-window inflow (eligible or
  # anomalous) -- P7's wallets_with_inflow, so the adopted denominators are whole
  WA <- stats::aggregate(wy[, c("eligible", "atomic", "same_tx", "block_unknown", "matched", "still_held",
                                "anomalous", "nonpos", "n_eligible", "n_atomic", "n_nonpos", num_cols)],
                         by = list(wallet = wy$wallet), FUN = function(x) sum(z0(x)))
  WA <- WA[WA$eligible + WA$anomalous > 0, , drop = FALSE]
  WA$role <- rw(WA$wallet)
  WA <- WA[order(WA$role, WA$wallet), , drop = FALSE]
  wallets <- WA$wallet
  E$wi <- match(E$wallet, wallets); C$wi <- match(C$wallet, wallets)
  if (anyNA(E$wi) || anyNA(C$wi)) stop("fit pieces from a wallet with no eligible dollars -- the tables disagree")
  X4 <- cell_design(cells, role_levels, token_levels, sp4)
  XI <- cell_design(cells, role_levels, token_levels, sp4, sp3, interaction = TRUE)
  list(E = E, C = C, cells = cells, cc = cc, WA = WA, wallets = wallets, roles = role_levels,
       tokens = token_levels, sp4 = sp4, sp3 = sp3, X4 = X4, XI = XI, cbin = cbin_width,
       wy = wy, npieces = sum(E$n) + sum(C$n))
}

# the replicate's cell statistics under wallet multiplicities m
rep_tables <- function(S, m) {
  me <- m[S$E$wi]; mc <- m[S$C$wi]
  Ea <- rowsum(cbind(W = S$E$W * me, S1 = S$E$S1 * me, S2 = S$E$S2 * me, n = S$E$n * me), S$E$cell, reorder = TRUE)
  Ca <- if (nrow(S$C)) rowsum(cbind(V = S$C$V * mc, n = S$C$n * mc), S$C$ccell, reorder = TRUE) else
    matrix(numeric(0), 0, 2, dimnames = list(NULL, c("V", "n")))
  Ea <- Ea[Ea[, "W"] > 0, , drop = FALSE]; Ca <- Ca[Ca[, "V"] > 0, , drop = FALSE]
  ecell <- as.integer(rownames(Ea)); ccell <- as.integer(rownames(Ca))
  U <- numeric(nrow(S$cells))                                   # non-atomic dollars per cell
  U[ecell] <- U[ecell] + Ea[, "W"]
  if (nrow(Ca)) {
    cu <- rowsum(Ca[, "V"], S$cc$cell[ccell], reorder = TRUE)
    U[as.integer(rownames(cu))] <- U[as.integer(rownames(cu))] + cu[, 1]
  }
  list(ecell = ecell, Ea = Ea, ccell = ccell, Ca = Ca, U = U,
       npieces = sum(Ea[, "n"]) + sum(Ca[, "n"]))
}

fit_rep <- function(S, T, X, start = NULL) {
  f <- fit_lognormal_ss(X, T$ecell, T$Ea[, "W"], T$Ea[, "S1"], T$Ea[, "S2"],
                        S$cc$cell[T$ccell], S$cc$cbin[T$ccell] * S$cbin, T$Ca[, "V"], start = start)
  # the time-scale log-likelihood on mean-1-per-piece weights: add back the
  # constants and the -log t Jacobian of the exits, then rescale
  tot <- sum(T$Ea[, "W"]) + sum(T$Ca[, "V"])
  f$loglik <- (f$ll_norm - sum(T$Ea[, "W"]) / tot * 0.5 * log(2 * pi) - sum(T$Ea[, "S1"]) / tot) * T$npieces
  f
}

# ---- the reported quantities ---------------------------------------------------
# pi_g: arrival-block exit share of eligible dollars; D_g(h): tab:dwell's share
# out within h on the AFT population (eligible dollars) and on the adopted
# denominator (eligible + anomalous) -- both from the per-wallet sums, weighted by m
group_sums <- function(S, m, cols) {
  g <- S$WA$role; M <- as.matrix(S$WA[, cols, drop = FALSE]) * m
  r <- rowsum(M, g, reorder = TRUE)
  rbind(r, ALL = colSums(M))
}
descriptives <- function(S, m) {
  nc <- paste0("num_", H_SEC)
  G <- group_sums(S, m, c("eligible", "atomic", "same_tx", "block_unknown", "anomalous", nc))
  list(pi = G[, "atomic"] / G[, "eligible"], same_tx = G[, "same_tx"] / G[, "eligible"],
       unknown = G[, "block_unknown"] / G[, "eligible"],
       d_aft = G[, nc, drop = FALSE] / G[, "eligible"],
       d_adopted = G[, nc, drop = FALSE] / (G[, "eligible"] + G[, "anomalous"]),
       anomalous_share = G[, "anomalous"] / (G[, "eligible"] + G[, "anomalous"]))
}
# implied share out within h: pi_g + (1 - pi_g) Fbar_g(h), where Fbar_g is the
# fitted F+ averaged over group g's non-atomic dollars -- the model's version of
# tab:dwell's share, over the same population
implied_shares <- function(S, coef, sigma, U, pi, hours = H_SEC / 3600, dist = "lognormal", X = S$X4) {
  b <- coef; b[is.na(b)] <- 0
  lp <- drop(X %*% b)
  grp <- S$cells$role
  out <- vapply(hours, function(h) {
    Fp <- cdf_family(h, lp, sigma, dist)
    fb <- c(tapply(U * Fp, grp, sum) / tapply(U, grp, sum), ALL = sum(U * Fp) / sum(U))
    fb }, numeric(length(unique(grp)) + 1L))
  if (is.null(dim(out))) out <- matrix(out, ncol = length(hours))
  rn <- c(sort(unique(grp)), "ALL"); dimnames(out) <- list(rn, paste0("h", format(hours, trim = TRUE)))
  pv <- pi[rn]
  sweep(sweep(out, 1, 1 - pv, `*`), 1, pv, `+`)
}
# the reference profile: Unidentified, the reference token, a given inflow week
ref_rows <- function(S, weeks, role = REF_ROLE, interaction = FALSE) {
  cells <- data.frame(role = role, token = S$tokens[1], week = weeks, stringsAsFactors = FALSE)
  cell_design(cells, S$roles, S$tokens, S$sp4, S$sp3, interaction = interaction)
}
role_ratios <- function(coef, roles) setNames(exp(unname(coef[paste0("role:", roles[-1])])), roles[-1])
# role g against Unidentified at inflow week t under the role-by-calendar model
role_ratios_at <- function(S, coef_int, weeks) {
  b <- coef_int; b[is.na(b)] <- 0
  do.call(rbind, lapply(S$roles[-1], function(g) {
    Xg <- ref_rows(S, weeks, g, TRUE); X0 <- ref_rows(S, weeks, REF_ROLE, TRUE)
    data.frame(role = g, week = weeks, time_ratio = exp(drop((Xg - X0) %*% b))) }))
}

# ---- the wallet draw and the replacement rule --------------------------------
# Hierarchy convention (hier_boot_lib.R::resample_wallets, hier_boot_chunk.R):
# replicate r is seeded set.seed(BOOT_SEED + r); wallets are drawn WITH
# replacement WITHIN ROLE, so every role keeps its wallet count; wallets sorted
# by address within role. Returns multiplicities over S$wallets.
draw_multiplicity <- function(S, r, seed) {
  set.seed(seed + r)
  g <- split(seq_along(S$wallets), S$WA$role)
  draw <- unlist(lapply(g, function(ix) ix[sample.int(length(ix), length(ix), replace = TRUE)]), use.names = FALSE)
  tabulate(draw, nbins = length(S$wallets))
}
# run replicates 1..B; a replicate whose fits fail is replaced by the next index
# (B+1, B+2, ...) until B succeed -- the rule of job_boot_replace_merge.sh
# (68, 185 -> 501, 502). f(r) must return list(ok = TRUE/FALSE, ...).
run_replicates <- function(B, f, cores = 1L, max_extra = B) {
  ap <- function(ix) if (cores > 1L) parallel::mclapply(ix, f, mc.cores = cores, mc.preschedule = FALSE) else lapply(ix, f)
  res <- ap(seq_len(B)); names(res) <- seq_len(B)
  okf <- function(x) is.list(x) && isTRUE(x$ok)   # a crashed worker returns a try-error string
  nxt <- B + 1L
  while (sum(vapply(res, okf, TRUE)) < B && nxt <= B + max_extra) {
    need <- B - sum(vapply(res, okf, TRUE))
    ix <- seq.int(nxt, length.out = need)
    more <- ap(ix); names(more) <- ix
    res <- c(res, more); nxt <- nxt + need
  }
  ok <- vapply(res, okf, TRUE)
  list(results = res[ok], failures = res[!ok], failed = as.integer(names(res)[!ok]),
       replacements = as.integer(names(res)[ok & as.integer(names(res)) > B]), n_ok = sum(ok), B = B)
}
pct <- function(v) { v <- v[is.finite(v)]; if (!length(v)) return(c(NA_real_, NA_real_))
  unname(stats::quantile(v, c(0.025, 0.975), type = 7)) }
