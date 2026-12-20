# grid_glmm.R -- maximum likelihood for a logistic GLMM with one scalar random intercept, the likelihood integrated on a fixed fine grid instead of by Gauss-Hermite quadrature.
# Why: the I = 0 part's intercept SD is ~11 on the logit scale. A wallet-episode whose weeks are all at I = 0 (or none are) has a lopsided integrand: sharp on one side, decaying only at the
# SD-11 normal rate on the other. lme4's adaptive Gauss-Hermite rule centres its nodes at the mode and scales them by the curvature there, which misses that shoulder: per such cluster the 25-node
# rule is off by up to ~+0.008 log-units at SD 11 and ~-0.015 at SD 19; mixed clusters are exact (scratch test 2026-11-08, agq_acc.R). Summed over the panel that is consistent with P6(e)'s 1.78 gap
# (lme4 -3466.70 against P6(e)'s fine-grid -3468.48 at the same parameters), and it changes with the SD, so it moves the optimum. The grid integral here is exact to ~1e-10 per cluster.
#   L_i(b, s) = sum_g w_g prod_{t in i} p(y_t | x_t'b + s z_g),   z_g a fixed grid on [-zmax, zmax] (step zstep),   w_g = phi(z_g) * zstep
# The grid is fixed in z (standardised) units, so the objective is smooth in (b, log s), and the gradient is analytic:
#   d log L_i / d b  = sum_t x_t (y_t - E_i[p_t(z)])          d log L_i / d s = sum_t (y_t E_i[z] - E_i[p_t(z) z])          (E_i: the cluster's posterior weights on the grid)
# Each cluster's log-integrand is concave in z (logistic log-likelihood plus a normal log-density), so the C++ loop finds its mode by ternary search and walks out until it is PRUNE log-units
# below the peak; every grid point it skips carries less than exp(-PRUNE) of the peak. Parameters: c(b, log s). Rows are sorted by cluster.
GRID_CPP <- '
#include <Rcpp.h>
#include <cmath>
#include <vector>
using namespace Rcpp;
static inline double lpl(double v) { return v >= 0 ? -std::log1p(std::exp(-v)) : v - std::log1p(std::exp(v)); }   // log(plogis(v))
// [[Rcpp::export]]
List grid_eval_cpp(NumericVector eta, IntegerVector y, IntegerVector cs, IntegerVector ce, NumericVector z, NumericVector lw, double s, bool grad, double prune) {
  const int G = z.size(), nc = cs.size(), n = eta.size();
  double ll = 0, gs = 0; long long work = 0; NumericVector r(n);
  std::vector<double> A(G, -INFINITY), W(G, 0.0); std::vector<char> done(G, 0);
  for (int i = 0; i < nc; ++i) {
    const int a = cs[i], b = ce[i];
    auto f = [&](int g) -> double { if (done[g]) return A[g]; const double u = s * z[g]; double acc = lw[g];
      for (int t = a; t < b; ++t) { const double v = eta[t] + u; acc += y[t] ? lpl(v) : lpl(-v); } work += (b - a); A[g] = acc; done[g] = 1; return acc; };
    int lo = 0, hi = G - 1;                                   // ternary search for the mode of a concave sequence
    while (hi - lo > 2) { const int m1 = lo + (hi - lo) / 3, m2 = hi - (hi - lo) / 3; if (f(m1) < f(m2)) lo = m1 + 1; else hi = m2 - 1; }
    int gm = lo; for (int g = lo + 1; g <= hi; ++g) if (f(g) > f(gm)) gm = g;
    const double mx = f(gm); int L = gm, R = gm;
    while (L > 0 && f(L - 1) > mx - prune) --L;
    while (R < G - 1 && f(R + 1) > mx - prune) ++R;
    double den = 0; for (int g = L; g <= R; ++g) { W[g] = std::exp(A[g] - mx); den += W[g]; }
    ll += mx + std::log(den);
    if (grad) { double Ez = 0; for (int g = L; g <= R; ++g) { W[g] /= den; Ez += W[g] * z[g]; }
      for (int t = a; t < b; ++t) { double ep = 0, epz = 0;
        for (int g = L; g <= R; ++g) { const double p = 1.0 / (1.0 + std::exp(-(eta[t] + s * z[g]))); ep += W[g] * p; epz += W[g] * p * z[g]; }
        r[t] = y[t] - ep; gs += y[t] * Ez - epz; } work += (long long)(b - a) * (R - L + 1); }
    for (int g = 0; g < G; ++g) if (done[g]) { done[g] = 0; A[g] = -INFINITY; }   // reset for the next cluster
  }
  return List::create(_["value"] = ll, _["r"] = r, _["gs"] = gs, _["work"] = (double)work);
}'
grid_compile <- function() { if (!exists("grid_eval_cpp", mode = "function")) Rcpp::sourceCpp(code = GRID_CPP, env = globalenv()); invisible(TRUE) }
grid_setup <- function(X, y, cl, zstep = 0.005, zmax = 8.5, prune = 50) {
  stopifnot(nrow(X) == length(y), length(y) == length(cl), all(y %in% c(0, 1)))
  cl <- as.character(cl); o <- order(cl, method = "radix"); X <- X[o, , drop = FALSE]; y <- as.integer(y[o]); cl <- cl[o]
  r <- rle(cl); ce <- cumsum(r$lengths); cs <- ce - r$lengths
  z <- seq(-zmax, zmax, by = zstep); list(X = X, y = y, cl = cl, cs = as.integer(cs), ce = as.integer(ce), z = z, lw = dnorm(z, log = TRUE) + log(zstep), zstep = zstep, zmax = zmax, prune = prune,
    nclus = length(cs), order = o, clusters = r$values)
}
# log-likelihood and its gradient with respect to c(b, log s)
grid_eval <- function(par, S, grad = TRUE) {
  p <- ncol(S$X); s <- exp(par[p + 1L]); eta <- drop(S$X %*% par[seq_len(p)])
  o <- grid_eval_cpp(eta, S$y, S$cs, S$ce, S$z, S$lw, s, grad, S$prune)
  list(value = o$value, gradient = if (grad) c(drop(crossprod(S$X, o$r)), o$gs * s) else NULL, work = o$work)
}
# BFGS on the exact likelihood from par0 = c(b, log s); fn and gr share one evaluation. trace(k, value, par) is called after each new evaluation
grid_fit <- function(S, par0, maxit = 5000L, reltol = 1e-15, trace = NULL) {
  cache <- new.env(); nev <- 0L
  ev <- function(par) { if (is.null(cache$par) || !identical(par, cache$par)) { cache$par <- par; cache$r <- grid_eval(par, S); nev <<- nev + 1L
    if (!is.null(trace)) trace(nev, cache$r$value, par) }; cache$r }
  t0 <- proc.time()[["elapsed"]]
  o <- optim(par0, function(p) -ev(p)$value, function(p) -ev(p)$gradient, method = "BFGS", control = list(maxit = maxit, reltol = reltol))
  r <- grid_eval(o$par, S); list(par = o$par, logLik = r$value, gradient = r$gradient, max_abs_grad = max(abs(r$gradient)), convergence = o$convergence, message = if (is.null(o$message)) "" else o$message,
    evaluations = nev, seconds = proc.time()[["elapsed"]] - t0)
}
# BFGS to convergence, then restarted from its own solution until a restart gains less than tol (BFGS's Hessian estimate is rebuilt at each restart)
grid_fit_restart <- function(S, par0, tol = 1e-6, max_fits = 6L, trace = NULL) {
  fit <- grid_fit(S, par0, trace = trace); hist <- fit$logLik; k <- 1L
  while (k < max_fits) { f2 <- grid_fit(S, fit$par, trace = trace); k <- k + 1L; hist <- c(hist, f2$logLik); g <- f2$logLik - fit$logLik; if (g > 0) fit <- f2; if (g < tol) break }
  fit$fits <- k; fit$logLik_history <- hist; fit$converged <- k < max_fits || (length(hist) > 1 && diff(tail(hist, 2)) < tol); fit
}
# the snapshot tp_marg / tp_std read: cond (named, in the design's column order), re_sd, disp
grid_snap <- function(par, cn, logLik = NA_real_) { p <- length(cn); list(cond = stats::setNames(par[seq_len(p)], cn), disp = numeric(0), re_sd = exp(par[p + 1L]), logLik = logLik, df = p + 1L) }
# conditional modes of the intercepts at par (what lme4's ranef() returns at its solution): per cluster, argmax_u sum_t log p(y_t | eta_t + u) - u^2 / (2 s^2), by vectorised Newton with step halving
grid_modes <- function(par, S, tol = 1e-10, maxit = 200L) {
  p <- ncol(S$X); s2 <- exp(2 * par[p + 1L]); eta <- drop(S$X %*% par[seq_len(p)]); f <- rep(seq_len(S$nclus), S$ce - S$cs); ys <- rowsum(as.numeric(S$y), f, reorder = FALSE)[, 1]
  h <- function(u) { v <- eta + u[f]; rowsum(S$y * v - pmax(v, 0) - log1p(exp(-abs(v))), f, reorder = FALSE)[, 1] - u^2 / (2 * s2) }
  u <- numeric(S$nclus); hu <- h(u)
  for (it in seq_len(maxit)) { pr <- plogis(eta + u[f]); g <- ys - rowsum(pr, f, reorder = FALSE)[, 1] - u / s2; H <- rowsum(pr * (1 - pr), f, reorder = FALSE)[, 1] + 1 / s2
    st <- g / H; un <- u + st; hn <- h(un); k <- 0L
    while (any(bad <- hn < hu - 1e-12) && k < 40L) { st[bad] <- st[bad] / 2; un[bad] <- u[bad] + st[bad]; hn <- h(un); k <- k + 1L }
    u <- un; hu <- hn; if (max(abs(st)) < tol) break }
  stats::setNames(u, S$clusters)
}
# Hessian of the log-likelihood in c(b, log s) by central differences of the analytic gradient; symmetrised
grid_hessian <- function(par, S, h = 1e-5) { k <- length(par); H <- matrix(0, k, k)
  for (j in seq_len(k)) { e <- numeric(k); e[j] <- h; H[, j] <- (grid_eval(par + e, S)$gradient - grid_eval(par - e, S)$gradient) / (2 * h) }
  (H + t(H)) / 2 }
