#!/usr/bin/env Rscript
# ============================================================
# hier_lib.R -- the testable core of the WEEKLY HIERARCHY (task A).
#
# hier_build.R sources this; test_hier_build.R sources it directly. The
# hierarchy's whole point is that one wallet-week decomposes into a chain of
# decisions, so the decomposition has to be exactly right before any fit is
# worth running.
#
# ---------------------------------------------------------------------------
# THE CHAIN, and what each node is defined on.
#
#   A_E = P_t * (eth_in + eth_out)      dollars   |  A_E_eth = eth_in + eth_out
#   A_S = sc_in + sc_out                dollars (stablecoins at the peg)
#   H_a = 1{A_a > 0}                    per asset
#   Z   = 1{H_E + H_S > 0}              any activity                 ALL rows
#   B   = H_E * H_S                     both assets                  Z == 1
#   C   = H_S                           the single asset is SC       Z == 1 & B == 0
#   I_a = (in - out)/(in + out)         signed imbalance             H_a == 1
#   M_a = |I_a|                         magnitude                    H_a == 1
#   D_a = 1{I_a > 0}                    direction                    M_a > eps
#
# Each node is NA where its decision is not defined -- never 0. A zero there
# would enter a fit as a decided outcome for a wallet-week in which the
# decision was never faced.
#
# THE PARTICIPATION IDENTITIES the fits have to reproduce:
#   p     = Pr(Z = 1)
#   rho   = Pr(B = 1 | Z = 1)
#   omega = Pr(C = 1 | Z = 1, B = 0)
#   q_S   = rho + (1 - rho) * omega          = Pr(H_S = 1 | Z = 1)
#   q_E   = rho + (1 - rho) * (1 - omega)    = Pr(H_E = 1 | Z = 1)
# hier_identities() computes these from the constructed columns so the fitted
# versions have a model-free counterpart to be checked against.
#
# EPS IS PRE-SPECIFIED, NOT TUNED. eps = 1e-6 is a NUMERICAL floor separating a
# genuinely balanced week (in == out to machine precision) from a directional
# one; it is not a materiality threshold. The materiality question is answered
# separately by the $1 leg floor, and both are reported.
#
# THE $1 FLOOR CHANGES H, SO IT CANNOT BE ON WHEN THE STREAM COUNTS ARE
# ASSERTED. tab:streams' n+ counts are RAW positive-cell counts. Applying the
# floor first would drop sub-dollar legs, move H, and the assertion would fail
# for a reason that has nothing to do with the construction. So the build
# computes BOTH and asserts on the raw set.
# ============================================================

EPS_DEFAULT <- 1e-6
ASSETS <- c("Ether", "Stablecoin")
STAGES <- c("overall_activity", "both_assets", "single_is_stablecoin")

# One row per wallet-week. `price` is the contemporaneous weekly VWAP.
# floor_usd applies a materiality floor to the LEGS before anything else; 0
# disables it. Returns every node of the chain plus the raw legs.
make_hierarchy <- function(eth_in, eth_out, sc_in, sc_out, price,
                           eps = EPS_DEFAULT, floor_usd = 0) {
  n <- length(eth_in)
  stopifnot(length(eth_out) == n, length(sc_in) == n, length(sc_out) == n,
            length(price) == n)
  # legs in dollars first, so a single floor applies on one scale
  eE_in <- price * eth_in; eE_out <- price * eth_out
  eS_in <- sc_in;          eS_out <- sc_out
  if (floor_usd > 0) {
    eE_in[eE_in < floor_usd] <- 0; eE_out[eE_out < floor_usd] <- 0
    eS_in[eS_in < floor_usd] <- 0; eS_out[eS_out < floor_usd] <- 0
  }
  A_E <- eE_in + eE_out
  A_S <- eS_in + eS_out
  A_E_eth <- ifelse(price > 0, A_E / price, NA_real_)   # the ETH-unit variant
  H_E <- as.integer(A_E > 0); H_S <- as.integer(A_S > 0)
  Z <- as.integer(H_E + H_S > 0)
  B <- ifelse(Z == 1L, H_E * H_S, NA_integer_)
  C <- ifelse(Z == 1L & !is.na(B) & B == 0L, H_S, NA_integer_)
  imb <- function(i, o, h) ifelse(h == 1L, (i - o) / (i + o), NA_real_)
  I_E <- imb(eE_in, eE_out, H_E); I_S <- imb(eS_in, eS_out, H_S)
  M_E <- abs(I_E); M_S <- abs(I_S)
  dir <- function(I, M) ifelse(!is.na(M) & M > eps, as.integer(I > 0), NA_integer_)
  data.frame(
    eth_in_usd = eE_in, eth_out_usd = eE_out, sc_in_usd = eS_in, sc_out_usd = eS_out,
    A_E = A_E, A_E_eth = A_E_eth, A_S = A_S,
    H_E = H_E, H_S = H_S, Z = Z, B = B, C = C,
    I_E = I_E, I_S = I_S, M_E = M_E, M_S = M_S,
    D_E = dir(I_E, M_E), D_S = dir(I_S, M_S),
    stringsAsFactors = FALSE)
}

# in = A(1+I)/2, out = A(1-I)/2 -- the reparameterization must be lossless, or
# (A, I) is not a re-expression of (in, out) and every fit below is fitting
# something other than the panel.
roundtrip <- function(A, I) list(inflow = A * (1 + I) / 2, outflow = A * (1 - I) / 2)

# RELATIVE, not absolute. The spec's "round-trips to 1e-9" cannot be read as an
# absolute dollar deviation: A_E runs to ~1e9 on this panel, where double
# precision carries ~1e-7 of absolute error at best (2.2e-16 relative). An
# absolute 1e-9 gate is unsatisfiable for floating-point reasons alone and would
# fail on a perfectly correct construction -- the standing "absolute tolerances
# without checking scale" trap. Both figures are returned so the report can
# state each.
roundtrip_maxdev <- function(A, I, inflow, outflow) {
  k <- is.finite(A) & is.finite(I) & is.finite(inflow) & is.finite(outflow)
  if (!any(k)) return(list(abs = NA_real_, rel = NA_real_, n = 0L))
  r <- roundtrip(A[k], I[k])
  da <- pmax(abs(r$inflow - inflow[k]), abs(r$outflow - outflow[k]))
  sc <- pmax(abs(inflow[k]), abs(outflow[k]), .Machine$double.eps)
  list(abs = max(da), rel = max(da / sc), n = sum(k))
}

# model-free counterparts of the fitted participation quantities
hier_identities <- function(H) {
  z <- H$Z == 1L
  p <- mean(H$Z)
  rho <- if (any(z)) mean(H$B[z]) else NA_real_
  sing <- z & !is.na(H$B) & H$B == 0L
  omega <- if (any(sing)) mean(H$C[sing]) else NA_real_
  # WHEN THERE ARE NO SINGLE-ASSET CELLS, omega is undefined and (1 - rho) is 0,
  # so the omega term contributes nothing -- but R evaluates 0 * NaN as NaN, not
  # 0, and q_S comes back NaN for a subgroup that is in fact q_S = 1. On the full
  # panel rho < 1 so this never fires; it fires on a resampled bootstrap
  # replicate or a small role subgroup where every active cell trades both
  # assets, which is exactly where a silent NaN would propagate into a band.
  wt <- 1 - rho
  qS <- if (isTRUE(wt == 0)) rho else rho + wt * omega
  qE <- if (isTRUE(wt == 0)) rho else rho + wt * (1 - omega)
  # the identities must agree with the direct conditional shares
  qS_direct <- if (any(z)) mean(H$H_S[z]) else NA_real_
  qE_direct <- if (any(z)) mean(H$H_E[z]) else NA_real_
  list(p = p, rho = rho, omega = omega, q_S = qS, q_E = qE,
       q_S_direct = qS_direct, q_E_direct = qE_direct,
       n = nrow(H), n_active = sum(z))
}

# The long-form participation frame for A1: one row per decision ACTUALLY FACED.
# Rows where a stage's decision is undefined are absent, not zero-filled.
participation_long <- function(H, keys) {
  mk <- function(y, keep, stage) {
    k <- which(keep & !is.na(y))
    if (!length(k)) return(NULL)
    cbind(data.frame(y = as.integer(y[k]), stage = stage, stringsAsFactors = FALSE),
          keys[k, , drop = FALSE])
  }
  z <- H$Z == 1L
  out <- rbind(
    mk(H$Z, rep(TRUE, nrow(H)), "overall_activity"),
    mk(H$B, z, "both_assets"),
    mk(H$C, z & !is.na(H$B) & H$B == 0L, "single_is_stablecoin"))
  out$stage <- factor(out$stage, levels = STAGES)
  out
}

# Long by asset for A2 (positive cells), A3 (active cells), A4 (M > eps).
#
# CENTRE (2026-10-05). log_amount is centred within asset. With centre = NULL -- the default,
# and every fit and emission up to v25 -- a frame is centred on its OWN mean. For a bootstrap
# replicate that is the replicate's mean, so log_amount_c = 0 meant a different amount in every
# replicate, and the A3/A4 curves drawn at log_amount_c = 0 were a different object from one
# replicate to the next (sd 0.16 to 0.19 in the constant, v25 task 9). A named vector by asset
# fixes the constant instead: frame_centres() of the FULL panel, so every replicate centres where
# the main fits do. frame_centres(H, ...) handed back to asset_long(H, ...) reproduces the
# default bit for bit (same values, same order, same mean()).
asset_long <- function(H, keys, what = c("throughput", "magnitude", "direction"),
                       eps = EPS_DEFAULT, centre = NULL) {
  what <- match.arg(what)
  one <- function(asset, A, M, D, h) {
    keep <- switch(what,
      throughput = h == 1L,
      magnitude  = h == 1L & is.finite(M),
      direction  = !is.na(D))
    k <- which(keep)
    if (!length(k)) return(NULL)
    v <- switch(what, throughput = A[k], magnitude = M[k], direction = as.numeric(D[k]))
    cbind(data.frame(value = v, asset = asset,
                     log_amount = log(A[k]), stringsAsFactors = FALSE),
          keys[k, , drop = FALSE])
  }
  out <- rbind(one("Ether", H$A_E, H$M_E, H$D_E, H$H_E),
               one("Stablecoin", H$A_S, H$M_S, H$D_S, H$H_S))
  if (is.null(out)) return(NULL)
  out$asset <- factor(out$asset, levels = ASSETS)
  # log_amount centered WITHIN asset, as the spec requires
  if (is.null(centre)) {
    out$log_amount_c <- ave(out$log_amount, out$asset,
                            FUN = function(x) x - mean(x[is.finite(x)], na.rm = TRUE))
  } else {
    a <- as.character(out$asset); need <- unique(a)
    if (is.null(names(centre)) || !all(need %in% names(centre)) || any(!is.finite(centre[need])))
      stop("asset_long: centre must give a finite constant for every asset in the frame (",
           paste(need, collapse = ", "), "); got ",
           if (is.null(names(centre))) "an unnamed vector" else paste(names(centre), collapse = ", "))
    out$log_amount_c <- out$log_amount - unname(centre[a])
  }
  out
}

# The constants asset_long() centres on by default, one per asset, from the frame it would build.
frame_centres <- function(H, keys, what = c("throughput", "magnitude", "direction"),
                          eps = EPS_DEFAULT) {
  what <- match.arg(what)
  d <- asset_long(H, keys, what, eps)
  if (is.null(d)) return(NULL)
  g <- split(d$log_amount, as.character(d$asset))
  vapply(g, function(x) mean(x[is.finite(x)], na.rm = TRUE), numeric(1))
}
