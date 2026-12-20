#!/usr/bin/env Rscript
# ============================================================
# hier_boot_lib.R -- TASK B core: simulate a whole wallet-week panel ALONG THE
# TREE from the fitted A1-A4 blocks.
#
# hier_boot_chunk.R sources this; test_hier_boot.R exercises it against known
# parameters. This is the part of task B that can be wrong without erroring:
# a replicate panel that is internally inconsistent -- H_S set where the tree
# said the wallet traded only Ether, M_S drawn on cells with no stablecoin
# activity, a direction on a perfectly balanced week -- refits perfectly and
# produces bands that are simply not about the model.
#
# ---------------------------------------------------------------------------
# THE TREE, in the order the spec gives it:
#   draw u_P (3-vector per episode), b (2-vector), m_S, d_S from the fitted blocks
#   -> Z   ~ Bern(p_i)                        every cell
#   -> B   ~ Bern(rho_i)                      cells with Z == 1
#   -> C   ~ Bern(omega_i)                    cells with Z == 1 & B == 0
#   -> H_E, H_S RECOVERED from (Z, B, C), not drawn again
#   -> A_a ~ Gamma(shape = nu_a, rate = nu_a/mu_ai)   cells with H_a == 1
#   -> M_S ~ ordered beta(eta, psi, phi)              cells with H_S == 1
#   -> D_S ~ Bern(pd_i)                               cells with M_S > eps
#
# H IS RECOVERED, NOT REDRAWN. Given the tree,
#   B == 1            -> H_E = 1, H_S = 1
#   B == 0 & C == 1   -> H_E = 0, H_S = 1
#   B == 0 & C == 0   -> H_E = 1, H_S = 0
#   Z == 0            -> H_E = 0, H_S = 0
# Drawing H_E and H_S independently instead would break the identity
# q_S = rho + (1-rho)*omega that the whole participation block is built on, and
# every replicate would still refit.
#
# THE FIXED-EFFECT PREDICTOR IS COMPUTED ONCE. X*beta does not change across
# replicates -- only the random effects and the draws do. Computing it once and
# adding fresh REs per replicate is what makes 500 replicates affordable, and it
# also guarantees every replicate sits on the SAME frozen bases.
#
# GAMMA CONVENTION, carried from the benchmark (verified there against
# glmmTMB's C++ source, 2026-07-15): shape nu = exp(eta_disp), mean mu, so the
# draw is rgamma(n, shape = nu, rate = nu/mu).
#
# ORDERED BETA CONVENTION, verified empirically 2026-09-08: psi are the two raw
# logit cutpoints, phi = exp(disp);
#   Pr(0) = 1 - plogis(eta - psi1), Pr(1) = plogis(eta - psi2),
#   middle ~ Beta(mu*phi, (1-mu)*phi) with mu = plogis(eta).
# ============================================================

suppressMessages({ library(glmmTMB); library(splines) })

# ---- draw episode-level random effects -------------------------------------
# Sigma comes from VarCorr, so it is the FITTED covariance rather than a
# re-parameterisation of it. n_ep draws of an n-dimensional vector.
draw_re <- function(Sigma, n_ep) {
  Sigma <- as.matrix(Sigma); n <- nrow(Sigma)
  if (n == 1L) return(matrix(rnorm(n_ep, 0, sqrt(Sigma[1, 1])), n_ep, 1L))
  ev <- eigen(Sigma, symmetric = TRUE)
  # a fitted covariance can be numerically indefinite at the boundary; clamp
  # rather than fail, and the caller reports it
  ev$values[ev$values < 0] <- 0
  Lt <- ev$vectors %*% diag(sqrt(ev$values), n) %*% t(ev$vectors)
  matrix(rnorm(n_ep * n), n_ep, n) %*% Lt
}

re_cov <- function(m, group) {
  v <- tryCatch(glmmTMB::VarCorr(m)[["cond"]][[group]], error = function(e) NULL)
  if (is.null(v)) return(NULL)
  as.matrix(v)
}

# ---- the fixed-effect linear predictors, computed ONCE ---------------------
# Returns everything the simulation needs that does not change across
# replicates. Each element is aligned to the ROWS OF H (the wallet-week panel),
# so the tree can be simulated cell by cell without re-deriving frames.
boot_prep <- function(fits, H, BS, EPS) {
  KEYS <- c("wallet_episode", "t_num", "tenure", "ETHPRICE_z", "T6MFF_z", "role")
  base <- attach_bases(H[, KEYS, drop = FALSE], BS)
  base$log_amount_c <- 0
  P <- list(eps = EPS, n = nrow(H), ep = H$wallet_episode,
            ep_idx = as.integer(H$wallet_episode), n_ep = nlevels(H$wallet_episode))
  lp <- function(m, nd) as.numeric(predict(m, newdata = nd, type = "link",
                                           re.form = NA, allow.new.levels = TRUE))
  # A1: one linear predictor per stage
  if (!is.null(fits$A1)) {
    P$eta_p <- lp(fits$A1, transform(base, stage = factor("overall_activity", levels = STAGES)))
    P$eta_rho <- lp(fits$A1, transform(base, stage = factor("both_assets", levels = STAGES)))
    P$eta_om <- lp(fits$A1, transform(base, stage = factor("single_is_stablecoin", levels = STAGES)))
    P$Sig_P <- re_cov(fits$A1, "wallet_episode")
    P$stage_order <- rownames(P$Sig_P)
  }
  # A2: one per asset, plus the per-asset Gamma shape
  if (!is.null(fits$A2)) {
    P$eta_AE <- lp(fits$A2, transform(base, asset = factor("Ether", levels = ASSETS)))
    P$eta_AS <- lp(fits$A2, transform(base, asset = factor("Stablecoin", levels = ASSETS)))
    P$Sig_A <- re_cov(fits$A2, "wallet_episode")
    P$asset_order <- rownames(P$Sig_A)
    d <- fixef(fits$A2)$disp
    # dispformula ~ 0 + asset gives one coefficient per asset, in ASSETS order
    P$nu <- setNames(exp(as.numeric(d)), sub("^asset", "", names(d)))
  }
  # A3: eta and the ordered-beta parts
  if (!is.null(fits$A3)) {
    P$eta_M <- lp(fits$A3, base)
    P$Sig_M <- re_cov(fits$A3, "wallet_episode")
    ob <- ordbeta_parts(fits$A3); P$psi <- ob$psi; P$phi <- ob$phi
    b3 <- fixef(fits$A3)$cond
    P$b3_amount <- if ("log_amount_c" %in% names(b3)) unname(b3[["log_amount_c"]]) else 0
  }
  # A4: eta at log_amount_c = 0 and M_S = 0; the M_S slope is applied per draw
  if (!is.null(fits$A4)) {
    b4 <- fixef(fits$A4)$cond
    P$beta_MS <- if ("M_S" %in% names(b4)) unname(b4[["M_S"]]) else 0
    P$b4_amount <- if ("log_amount_c" %in% names(b4)) unname(b4[["log_amount_c"]]) else 0
    nd4 <- base; nd4$M_S <- 0
    P$eta_D0 <- lp(fits$A4, nd4)
    P$Sig_D <- re_cov(fits$A4, "wallet_episode")
  }
  P
}

# ---- simulate one replicate panel ------------------------------------------
# Returns a data frame with the SAME columns hier_build.R produces, so the
# refits and the emission code do not know they are looking at a replicate.
#
# U SUPPLIES THE EPISODE EFFECTS instead of drawing them: hier_boot_calib.R
# passes the FITTED effects, or a shuffle of them, to measure what fresh draws
# change. U = NULL draws exactly as before, call for call, so a seed still gives
# the same panel (test_hier_boot_case.R holds that bit for bit).
#
# amount = TRUE applies A3's and A4's log_amount_c slopes to the SIMULATED
# throughput. The bootstrap has always drawn M_S and D_S at log_amount_c = 0
# while its refits estimate that slope; the calibration measures what that costs.
draw_U <- function(P) list(
  P = if (!is.null(P$Sig_P)) draw_re(P$Sig_P, P$n_ep) else matrix(0, P$n_ep, 3),
  A = if (!is.null(P$Sig_A)) draw_re(P$Sig_A, P$n_ep) else matrix(0, P$n_ep, 2),
  M = if (!is.null(P$Sig_M)) draw_re(P$Sig_M, P$n_ep) else matrix(0, P$n_ep, 1),
  D = if (!is.null(P$Sig_D)) draw_re(P$Sig_D, P$n_ep) else matrix(0, P$n_ep, 1))

simulate_tree <- function(P, H, U = NULL, amount = FALSE) {
  n <- P$n; ei <- P$ep_idx
  # (1) episode-level random effects, fresh every replicate
  if (is.null(U)) U <- draw_U(P)
  uP <- U$P; uA <- U$A; uM <- U$M; uD <- U$D

  # (2) participation, down the tree
  Z <- rbinom(n, 1L, plogis(P$eta_p + uP[ei, 1]))
  Bv <- rep(NA_integer_, n)
  k <- which(Z == 1L)
  if (length(k)) Bv[k] <- rbinom(length(k), 1L, plogis(P$eta_rho[k] + uP[ei[k], 2]))
  Cv <- rep(NA_integer_, n)
  k2 <- which(Z == 1L & !is.na(Bv) & Bv == 0L)
  if (length(k2)) Cv[k2] <- rbinom(length(k2), 1L, plogis(P$eta_om[k2] + uP[ei[k2], 3]))

  # (3) H is RECOVERED from the tree, never drawn independently
  H_E <- integer(n); H_S <- integer(n)
  b1 <- which(!is.na(Bv) & Bv == 1L);           H_E[b1] <- 1L; H_S[b1] <- 1L
  c1 <- which(!is.na(Cv) & Cv == 1L);                          H_S[c1] <- 1L
  c0 <- which(!is.na(Cv) & Cv == 0L);           H_E[c0] <- 1L

  # (4) throughput, on the cells the tree made active
  A_E <- rep(0, n); A_S <- rep(0, n)
  nuE <- P$nu[["Ether"]] %||% P$nu[[1]]; nuS <- P$nu[["Stablecoin"]] %||% P$nu[[2]]
  ke <- which(H_E == 1L)
  if (length(ke)) {
    mu <- exp(P$eta_AE[ke] + uA[ei[ke], 1]) * 1e6      # model is in millions
    A_E[ke] <- rgamma(length(ke), shape = nuE, rate = nuE / mu)
  }
  ks <- which(H_S == 1L)
  if (length(ks)) {
    mu <- exp(P$eta_AS[ks] + uA[ei[ks], 2]) * 1e6
    A_S[ks] <- rgamma(length(ks), shape = nuS, rate = nuS / mu)
  }

  # (5) stablecoin imbalance magnitude, ordered beta on the H_S cells
  M_S <- rep(NA_real_, n)
  if (length(ks)) {
    et <- P$eta_M[ks] + uM[ei[ks], 1]
    # centred over the H_S cells, as asset_long() centres the magnitude frame
    if (amount) { la <- log(A_S[ks]); et <- et + (P$b3_amount %||% 0) * (la - mean(la)) }
    p0 <- 1 - plogis(et - P$psi[1]); p1 <- plogis(et - P$psi[2])
    u <- runif(length(ks)); v <- numeric(length(ks))
    i0 <- u < p0; i1 <- u > (1 - p1); im <- !i0 & !i1
    v[i0] <- 0; v[i1] <- 1
    if (any(im)) { mu <- plogis(et[im]); v[im] <- rbeta(sum(im), mu * P$phi, (1 - mu) * P$phi) }
    M_S[ks] <- v
  }

  # (6) direction, only where a direction exists
  D_S <- rep(NA_integer_, n)
  kd <- which(!is.na(M_S) & M_S > P$eps)
  if (length(kd)) {
    et <- P$eta_D0[kd] + P$beta_MS * M_S[kd] + uD[ei[kd], 1]
    # centred over the direction cells, as asset_long() centres that frame
    if (amount) { la <- log(A_S[kd]); et <- et + (P$b4_amount %||% 0) * (la - mean(la)) }
    D_S[kd] <- rbinom(length(kd), 1L, plogis(et))
  }

  # (7) rebuild the panel columns the fits consume. I_S carries the sign back
  # so that the round-trip and the descriptive checks still mean something.
  I_S <- ifelse(is.na(D_S), M_S, ifelse(D_S == 1L, M_S, -M_S))
  out <- H
  out$Z <- Z; out$B <- Bv; out$C <- Cv
  out$H_E <- H_E; out$H_S <- H_S
  out$A_E <- A_E; out$A_S <- A_S
  out$M_S <- M_S; out$D_S <- D_S; out$I_S <- I_S
  out$sc_in_usd  <- ifelse(H_S == 1L, A_S * (1 + I_S) / 2, 0)
  out$sc_out_usd <- ifelse(H_S == 1L, A_S * (1 - I_S) / 2, 0)
  out$M_E <- NA_real_; out$I_E <- NA_real_; out$D_E <- NA_integer_
  out
}

# NULL -> b, and ALSO "" or NA -> b. hier_boot_chunk.R and hier_boot_merge.R
# define this nzchar-aware version at their top and THEN source this file, so a
# plain is.null() version here silently replaced theirs: an unset BOOT_SEED read
# as.integer("") = NA instead of the default (the `%||%`-on-empty-strings trap,
# found here 2026-09-15). The launchers export every variable, so it never fired.
`%||%` <- function(a, b) {
  if (is.null(a)) return(b)
  if (is.character(a) && length(a) == 1L && (is.na(a) || !nzchar(a))) return(b)
  a
}

# ---- every emitted quantity, for one replicate ------------------------------
# THE SAME QUANTITIES hier_emit.R COMPUTES, on the same reference grid. "The
# bootstrap recomputes every emitted quantity" only means something if the two
# are the same computation, so test_hier_boot_agree.R asserts that this function
# and hier_emit.R agree on the SAME fits to 1e-9. If they ever drift, that
# fixture fails rather than the bands quietly describing a different quantity.
#
# The five curves the spec names for the JOINT stablecoin band are q_S, E[A_S],
# Pr(M_S<0.1), median M_S and Pr(D_S=1); the others get per-curve bands.
# centre: NULL (each frame centred on its own mean, as before) or a list with elements
# throughput / magnitude / direction from frame_centres() -- the SAME constants the replicate's
# fits were centred with, or the headline's fitted values would be read off the wrong amounts.
boot_quantities <- function(fits, S, GRID, BS, EPS, NW, centre = NULL) {
  lp <- function(m, nd, ty, rf = NA) as.numeric(predict(m, newdata = nd, type = ty,
                                                        re.form = rf, allow.new.levels = TRUE))
  KEYS <- c("wallet_episode", "t_num", "tenure", "ETHPRICE_z", "T6MFF_z", "role")
  cur <- list(); head <- list()

  # MARGINALISED over the random effects, exactly as hier_emit.R does. If the
  # bands were built on u=0 curves while the point curves were population
  # averages, every band in fig:netting_paths would be a band about a different
  # object than the line it surrounds.
  g3 <- do.call(rbind, lapply(STAGES, function(s) { d <- GRID; d$stage <- s; d }))
  g3$stage <- factor(g3$stage, levels = STAGES)
  et <- lp(fits$A1, g3, "link")
  sdP <- re_sd_of(fits$A1, "wallet_episode")
  mp <- function(stg) marg_prob(et[g3$stage == stg], re_sd_lookup(sdP, stg))
  cur$p <- mp("overall_activity")
  cur$rho <- mp("both_assets")
  cur$omega <- mp("single_is_stablecoin")
  cur$q_S <- cur$rho + (1 - cur$rho) * cur$omega
  cur$q_E <- cur$rho + (1 - cur$rho) * (1 - cur$omega)

  g2 <- do.call(rbind, lapply(ASSETS, function(a) { d <- GRID; d$asset <- a; d }))
  g2$asset <- factor(g2$asset, levels = ASSETS)
  # POPULATION MEDIAN, matching hier_emit.R. exp() is monotone and median(u)=0,
  # so exp(eta) is the median path; the lognormal MEAN at A2's sd ~5.2 is ~8e5x
  # larger and tail-dominated. Bands must surround the same object the point
  # curve draws.
  et2 <- lp(fits$A2, g2, "link")
  cur$E_A_Ether <- exp(et2[g2$asset == "Ether"]) * 1e6
  cur$E_A_Stablecoin <- exp(et2[g2$asset == "Stablecoin"]) * 1e6

  ob <- ordbeta_parts(fits$A3)
  eg <- lp(fits$A3, GRID, "link")
  sdM <- re_sd_of(fits$A3, "wallet_episode")
  sdM <- if (is.null(sdM)) NA_real_ else unname(sdM[1])
  gq <- gh_nodes(sdM)
  qq <- lapply(seq_len(NW), function(i)
    ordbeta_quantities(eg[i] + gq$z, ob$psi, ob$phi, 0.1, w = gq$w))
  cur$Pr_M_0      <- vapply(qq, function(x) x$Pr0, numeric(1))
  cur$Pr_M_1      <- vapply(qq, function(x) x$Pr1, numeric(1))
  cur$Pr_M_lt_0.1 <- vapply(qq, function(x) x$Pr_lt_0.1, numeric(1))
  cur$median_M    <- vapply(qq, function(x) x$median, numeric(1))

  gd <- GRID; gd$M_S <- median(S$M_S, na.rm = TRUE)
  sdD <- re_sd_of(fits$A4, "wallet_episode")
  sdD <- if (is.null(sdD)) NA_real_ else unname(sdD[1])
  cur$Pr_D <- marg_prob(lp(fits$A4, gd, "link"), sdD)

  # headline: fitted over the ACTUAL cells of this replicate
  PLs <- attach_bases(participation_long(S, S[, KEYS, drop = FALSE]), BS)
  fv <- lp(fits$A1, PLs, "response", rf = NULL)
  hp <- mean(fv[PLs$stage == "overall_activity"], na.rm = TRUE)
  hr <- mean(fv[PLs$stage == "both_assets"], na.rm = TRUE)
  ho <- mean(fv[PLs$stage == "single_is_stablecoin"], na.rm = TRUE)
  head$p <- hp; head$rho <- hr; head$omega <- ho
  head$q_S <- hr + (1 - hr) * ho; head$q_E <- hr + (1 - hr) * (1 - ho)

  THs <- attach_bases(asset_long(S, S[, KEYS, drop = FALSE], "throughput", EPS,
                                 centre = centre[["throughput"]]), BS)
  THs$amount_millions <- THs$value / 1e6
  fvc <- lp(fits$A2, THs, "response", rf = NULL) * 1e6
  for (a in ASSETS) head[[paste0("median_E_A_", a)]] <- median(fvc[THs$asset == a], na.rm = TRUE)
  EA <- mean(fvc[THs$asset == "Stablecoin"], na.rm = TRUE)

  MGs <- attach_bases(asset_long(S, S[, KEYS, drop = FALSE], "magnitude", EPS,
                                 centre = centre[["magnitude"]]), BS)
  MGs <- MGs[MGs$asset == "Stablecoin", , drop = FALSE]
  ec <- lp(fits$A3, MGs, "link", rf = NULL)
  qh <- ordbeta_quantities(ec[is.finite(ec)], ob$psi, ob$phi, 0.1)
  head$Pr_M_S_0 <- qh$Pr0; head$Pr_M_S_1 <- qh$Pr1
  head$Pr_M_S_lt_0.1 <- qh$Pr_lt_0.1; head$median_M_S <- qh$median; head$E_M_S <- qh$Emean

  DRs <- attach_bases(asset_long(S, S[, KEYS, drop = FALSE], "direction", EPS,
                                 centre = centre[["direction"]]), BS)
  DRs <- DRs[DRs$asset == "Stablecoin", , drop = FALSE]
  DRs$M_S <- S$M_S[match(paste(DRs$wallet_episode, DRs$t_num), paste(S$wallet_episode, S$t_num))]
  head$Pr_D_S <- mean(lp(fits$A4, DRs, "response", rf = NULL), na.rm = TRUE)

  head$E_A_S_balanced <- EA * (1 - head$E_M_S)
  head$E_I_S <- expected_I(head$Pr_D_S, qh$E_given_gt_eps, qh$Pr_gt_eps)
  head$E_A_S_signed <- EA * head$E_I_S

  # random-effect spreads, for the replicate-mean/fit ratio the spec asks for
  spreads <- list()
  for (tg in names(fits)) {
    w <- tryCatch(re_block_wald_n(fits[[tg]], "wallet_episode"), error = function(e) NULL)
    if (is.null(w) || is.null(w$est)) next
    nm <- re_block_names(w$order)
    k <- startsWith(nm, "sd_")
    if (any(k)) spreads[[tg]] <- setNames(w$est[k], paste0(tg, ".", nm[k]))
  }
  list(curves = cur, headline = unlist(head), spreads = unlist(spreads))
}

# ---- consistency of a simulated replicate ----------------------------------
# Cheap, and it is the difference between a bad replicate being dropped and a
# bad replicate silently entering a band.
check_replicate <- function(S, eps) {
  bad <- character(0)
  if (any(S$Z == 0L & (S$H_E == 1L | S$H_S == 1L)))
    bad <- c(bad, "an inactive cell has an active asset")
  if (any(!is.na(S$B) & S$B == 1L & (S$H_E != 1L | S$H_S != 1L)))
    bad <- c(bad, "B == 1 without both assets active")
  if (any(S$Z == 1L & S$H_E == 0L & S$H_S == 0L))
    bad <- c(bad, "an active cell has neither asset")
  if (any(!is.na(S$M_S) & S$H_S != 1L))
    bad <- c(bad, "M_S defined off the stablecoin-active set")
  if (any(!is.na(S$D_S) & (is.na(S$M_S) | S$M_S <= eps)))
    bad <- c(bad, "a direction on a cell at or below eps")
  if (any(!is.na(S$M_S) & (S$M_S < 0 | S$M_S > 1)))
    bad <- c(bad, "M_S outside [0,1]")
  if (any(S$H_S == 1L & !(S$A_S > 0)))
    bad <- c(bad, "a stablecoin-active cell with non-positive throughput")
  bad
}

# ---- the WALLET bootstrap: resample whole wallets, within role (2026-09-15) ----
# BOOT_MODE=case in hier_boot_chunk.R. The tree above cannot reproduce the
# headline numbers' own composition. Those are averages over the ACTUAL cells,
# and the episodes that contribute the most cells are not a random draw from
# N(0, Sigma): on the PRIMARY panel they are the busy, two-asset, high-throughput,
# balanced ones. simulate_tree gives every episode fresh effects, independent of
# its length and of the other three fits, so each replicate's cell average
# drifts toward the model's population average -- p 0.873 against an estimate of
# 0.921, median stablecoin throughput $0.52M against $8.06M (hier_boot_calib.R
# measures it). Resampling wallets keeps a wallet's weeks, its episodes and all
# four behaviours together, so a replicate's average is about the same object.
#
# WALLETS, NOT EPISODES: two episodes of one address are not independent draws.
# WITHIN ROLE: every role keeps its wallet count, so no replicate loses a small
# role and with it the stage:role terms the refit estimates.
# A wallet drawn twice becomes two wallets -- each copy's episode ids get a
# "~b<k>" suffix -- or the refit would pool the copies into one random effect.
resample_wallets <- function(H, strata = "role") {
  ep <- as.character(H$wallet_episode)
  if (!all(grepl("_ep[0-9]+$", ep)))
    stop("wallet_episode ids must end in _ep<N> so the wallet can be recovered")
  w <- sub("_ep[0-9]+$", "", ep)
  lab <- tapply(as.character(H[[strata]]), w, function(x) if (length(unique(x)) == 1L) x[1] else NA_character_)
  lab <- setNames(as.character(lab), names(lab))
  if (anyNA(lab))
    stop("a wallet carries more than one ", strata, " label: ",
         paste(utils::head(names(lab)[is.na(lab)], 3), collapse = ", "))
  rows <- split(seq_len(nrow(H)), w)
  draw <- unlist(lapply(split(names(lab), lab), function(g)
    g[sample.int(length(g), length(g), replace = TRUE)]), use.names = FALSE)
  idx <- rows[draw]
  take <- unlist(idx, use.names = FALSE)
  out <- H[take, , drop = FALSE]
  out$wallet_episode <- factor(paste0(ep[take], "~b", rep(seq_along(draw), lengths(idx))))
  rownames(out) <- NULL
  out
}

# ============================================================
# ADDED 2026-09-16 for BOOTSTRAP DECISION 1 (Ben): a replicate must carry the
# ROLE CONTRASTS and the EVENT SHIFTS, not only the curves and the headline.
#
# The first corrected-panel ensemble stored curves/headline/spreads and threw
# the fits away. When the decision then asked for role-contrast intervals and
# the joint band over the 18 stablecoin event coefficients, nothing on disk
# could answer, and all 500 replicates had to be drawn again. boot_fixef() is
# the standing fix: keep every fit's whole fixed-effect vector, so a later
# contrast is a merge away instead of another 350 CPU-hours. It is cheap --
# a few hundred doubles per replicate against a 33 MB fit object.
# ============================================================

# the fixed effects of one fit as a plain named numeric. fixef() is used rather
# than summary(): the replicate needs point estimates only, and summary() would
# build the vcov on every fit for nothing.
boot_fixef <- function(m) {
  cf <- tryCatch(glmmTMB::fixef(m)$cond, error = function(e) NULL)
  if (is.null(cf) || !length(cf)) return(NULL)
  stats::setNames(as.numeric(cf), names(cf))
}

# the frozen event windows as an indicator matrix, one column per window. Same
# construction as hier_events.R's mk_ev; named differently so that sourcing both
# files cannot have one silently replace the other (the `%||%` lesson).
boot_ev_matrix <- function(t, EF) {
  M <- vapply(seq_len(nrow(EF)),
              function(i) as.numeric(t >= EF$t_lo[i] & t <= EF$t_hi[i]),
              numeric(length(t)))
  if (is.null(dim(M))) M <- matrix(M, nrow = length(t))
  colnames(M) <- EF$id
  M
}

# THE FOUR EVENT RIGHT-HAND SIDES. These DUPLICATE hier_events.R's r1-r4, which
# is the "written down once, implemented twice" trap. The duplication is held in
# check mechanically, not by care: hier_boot_merge.R REFUSES to emit event bands
# unless the event term names the replicates produced are exactly the term names
# hier_events.R wrote into hier_event_shifts.csv. If either specification moves,
# the two term sets stop matching and the merge stops.
BOOT_EVENT_RHS <- list(
  A1 = paste("y ~ 0 + stage + stage:CAL + stage:ETHPRICE_z + stage:T6MFF_z +",
             "stage:role + stage:EV + us(0 + stage | wallet_episode)"),
  A2 = paste("amount_millions ~ 0 + asset + asset:CAL + asset:TEN + asset:ETHPRICE_z +",
             "asset:T6MFF_z + asset:role + asset:EV + us(0 + asset | wallet_episode)"),
  A3 = paste("value ~ CAL + TEN + ETHPRICE_z + T6MFF_z + log_amount_c + role + EV +",
             "(1 | wallet_episode)"),
  A4 = paste("value ~ CAL + TEN + ETHPRICE_z + T6MFF_z + log_amount_c + M_S + role + EV +",
             "(1 | wallet_episode)"))
