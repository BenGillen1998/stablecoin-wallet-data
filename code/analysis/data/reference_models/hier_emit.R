#!/usr/bin/env Rscript
# ============================================================
# hier_emit.R -- TASK A, EMISSIONS. Turns the A1-A4 fits into the curves, the
# derived quantities, the role contrasts and tab:hier_headline.
#
#   Rscript hier_emit.R
#   Env: HIER_PANEL, HIER_FITS (hier_fits.rds), OUT_DIR_A, N_WEEKS [260]
#
# ---------------------------------------------------------------------------
# TWO KINDS OF NUMBER, AND THEY ARE NOT INTERCHANGEABLE.
#
#   CURVES are population-level (re.form = NA) on the 260-week grid with the
#   other covariates held at their reference setting -- role = Unidentified,
#   the standardised covariates at 0, tenure and log-amount at their medians.
#   That is what makes a calendar shape readable as a shape.
#
#   HEADLINE numbers are fitted means/medians over the ACTUAL cells, with each
#   cell's own covariates. The spec asks for "fitted mean over wallet-weeks",
#   which is not the curve evaluated anywhere.
#
# Reporting one as the other silently reweights every headline number, so both
# are emitted and both are labelled.
#
# A SECOND DISTINCTION, STATED RATHER THAN BURIED: a fitted per-cell value can
# be taken at u = 0 (the population-typical wallet, re.form = NA) or with that
# wallet's own random effect (re.form = NULL). For a log-link Gamma these differ
# by exp(sigma^2/2), which is not a rounding difference when sigma is large.
# Both are emitted, suffixed _pop and _cond, and the headline uses _cond because
# the spec asks for a median "over active cells" -- i.e. over the cells as they
# are, wallet effects included.
#
# THE DERIVED QUANTITIES ASSUME A AND M ARE CONDITIONALLY INDEPENDENT.
# E[A_S(1-M_S)] is formed as E[A_S] * (1 - E[M_S]) because A2 and A3 are
# SEPARATE fits: nothing in this design models their joint distribution given
# the covariates. That is a modelling assumption, not an identity, and it is
# stated here and in the report so it is not read as one. The signed-flow
# quantity uses the identity the spec supplies:
#   E[I_S] = (2 Pr(D=1 | M>eps) - 1) * E[M_S | M>eps] * Pr(M>eps)
# ============================================================

suppressMessages({ library(glmmTMB); library(splines) })
`%||%` <- function(a, b) {
  if (is.null(a)) return(b)
  if (is.character(a) && length(a) == 1L && (is.na(a) || !nzchar(a))) return(b)
  a
}
PANEL <- Sys.getenv("HIER_PANEL") %||% "hier_panel.rds"
FITSF <- Sys.getenv("HIER_FITS")  %||% "hier_fits.rds"
OUT   <- Sys.getenv("OUT_DIR_A")  %||% dirname(normalizePath(FITSF, mustWork = FALSE))
NW    <- as.integer(Sys.getenv("N_WEEKS") %||% "260")
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
for (f in c("hier_lib.R", "hier_fit_lib.R", "hier_targets.R"))
  if (!file.exists(f)) stop("missing ", f, " beside this script")
source("hier_lib.R"); source("hier_fit_lib.R"); source("hier_targets.R")

L <- character(0); viol <- character(0)
add  <- function(fmt, ...) { l <- sprintf(fmt, ...); cat(l, "\n"); L <<- c(L, l) }
flag <- function(fmt, ...) { m <- sprintf(fmt, ...); viol <<- c(viol, m); add("  ** %s", m) }

add("hier_emit.R (task A, emissions) run on %s", format(Sys.time()))
for (s in c("hier_emit.R", "hier_fit_lib.R", "hier_lib.R", "hier_targets.R"))
  if (file.exists(s)) add("script : %-16s md5 %s", s, tools::md5sum(s))
add("slurm  : job %s", Sys.getenv("SLURM_JOB_ID", "n/a"))

H  <- readRDS(PANEL)
FF <- readRDS(FITSF)
BS <- FF$bases              # the frozen bases, restored for the formulas
EPS <- FF$eps %||% (attr(H, "eps") %||% 1e-6)
fits <- FF$fits
add("panel  : %d wallet-weeks | fits: %s | eps %.3g",
    nrow(H), paste(names(fits), collapse = ", "), EPS)
add("balance: %s", attr(H, "balance_rule") %||%
      "not recorded -- a pre-2026-09-15 panel: A3's zero class is M_S == 0 exactly, A4 drops M_S <= eps")

# ---- reference grid for the curves -----------------------------------------
ref_lvl <- levels(H$role)[1]
grid <- data.frame(
  t_num = seq_len(NW),
  tenure = median(H$tenure, na.rm = TRUE),
  ETHPRICE_z = 0, T6MFF_z = 0,
  role = factor(ref_lvl, levels = levels(H$role)),
  wallet_episode = factor(levels(H$wallet_episode)[1], levels = levels(H$wallet_episode)),
  log_amount_c = 0, stringsAsFactors = FALSE)
grid <- attach_bases(grid, BS)
add("curves : %d-week grid | role = %s | standardised covariates at 0 | tenure %.0f",
    NW, ref_lvl, grid$tenure[1])

pred_safe <- function(m, nd, type, reform = NA) {
  tryCatch(as.numeric(predict(m, newdata = nd, type = type, re.form = reform,
                              allow.new.levels = TRUE)),
           error = function(e) { flag("prediction failed: %s", conditionMessage(e)); rep(NA_real_, nrow(nd)) })
}

CURVES <- list(); HEAD <- list()

# ---- A1 participation curves ----------------------------------------------
if (!is.null(fits$A1)) {
  add(""); add("=== A1: participation curves ===")
  g3 <- do.call(rbind, lapply(STAGES, function(s) { d <- grid; d$stage <- s; d }))
  g3$stage <- factor(g3$stage, levels = STAGES)
  # POPULATION-AVERAGE, not u = 0. A1's both_assets RE has sd ~9.4 on the logit
  # scale, where the two differ by four orders of magnitude (see hier_fit_lib.R).
  et <- pred_safe(fits$A1, g3, "link")
  sdP <- re_sd_of(fits$A1, "wallet_episode")
  gp <- function(stg) {
    e <- et[g3$stage == stg]; sd <- re_sd_lookup(sdP, stg)
    list(marg = marg_prob(e, sd), pop = plogis(e), sd = sd)
  }
  a <- gp("overall_activity"); b <- gp("both_assets"); c_ <- gp("single_is_stablecoin")
  P <- a$marg; RHO <- b$marg; OM <- c_$marg
  add("  RE sd by stage: overall %.3f | both %.3f | single %.3f",
      a$sd, b$sd, c_$sd)
  add("  curves are POPULATION-AVERAGE E_u[p(eta+u)]; the u=0 values are kept as _pop")
  qS <- RHO + (1 - RHO) * OM
  qE <- RHO + (1 - RHO) * (1 - OM)
  qS_pop <- b$pop + (1 - b$pop) * c_$pop
  qE_pop <- b$pop + (1 - b$pop) * (1 - c_$pop)
  CURVES$participation <- data.frame(week = seq_len(NW), p = P, rho = RHO, omega = OM,
                                     q_S = qS, q_E = qE,
                                     p_pop = a$pop, rho_pop = b$pop, omega_pop = c_$pop,
                                     q_S_pop = qS_pop, q_E_pop = qE_pop,
                                     stringsAsFactors = FALSE)
  add("  week 1  p %.4f rho %.4f omega %.4f q_S %.4f q_E %.4f", P[1], RHO[1], OM[1], qS[1], qE[1])
  add("  week %d p %.4f rho %.4f omega %.4f q_S %.4f q_E %.4f", NW,
      P[NW], RHO[NW], OM[NW], qS[NW], qE[NW])
  # headline: fitted means over the ACTUAL cells
  PL <- attach_bases(participation_long(H, H[, c("wallet_episode","t_num","tenure","ETHPRICE_z","T6MFF_z","role")]), BS)
  fv <- pred_safe(fits$A1, PL, "response", reform = NULL)
  hp   <- mean(fv[PL$stage == "overall_activity"], na.rm = TRUE)
  hrho <- mean(fv[PL$stage == "both_assets"], na.rm = TRUE)
  hom  <- mean(fv[PL$stage == "single_is_stablecoin"], na.rm = TRUE)
  HEAD$p <- hp; HEAD$rho <- hrho; HEAD$omega <- hom
  HEAD$q_S <- hrho + (1 - hrho) * hom
  HEAD$q_E <- hrho + (1 - hrho) * (1 - hom)
  add("  headline (fitted means over cells): p %.4f | rho %.4f | omega %.4f | q_S %.4f | q_E %.4f",
      hp, hrho, hom, HEAD$q_S, HEAD$q_E)
  # the model-free counterparts, as a construction check
  id <- hier_identities(H)
  add("  model-free                        : p %.4f | rho %.4f | omega %.4f | q_S %.4f | q_E %.4f",
      id$p, id$rho, id$omega, id$q_S, id$q_E)
  if (abs(hp - id$p) > 0.02) flag("fitted p %.4f is far from the model-free %.4f", hp, id$p)
  # THE PAPER'S TARGET, WHICH THE MODEL-FREE COMPARISON ABOVE DOES NOT TEST.
  # The acceptance criterion is "Z reproduces the 8.6% all-inactive share", i.e.
  # p ~ 0.914. Comparing fitted p to the CONSTRUCTED panel's own p only checks
  # that the fit tracks whatever was built -- and if the $1 leg floor moved the
  # inactive share, both numbers move together and agree while neither matches
  # the paper. The 2026-09-08 run did exactly that: gates passed at 8.58%
  # inactive with the floor OFF, while the fitted panel (floor ON) sat at 11.28%
  # and nothing compared the two.
  # WHICH TARGET (2026-09-17): the same per-panel resolution as the build gates
  # (hier_targets.R), so a new roster is no longer held to the adopted 8.6%.
  # TARGET_INACTIVE still overrides it when set explicitly.
  TGE <- resolve_build_targets(attr(H, "panel_md5"))
  TARGET_INACTIVE <- if (nzchar(Sys.getenv("TARGET_INACTIVE"))) as.numeric(Sys.getenv("TARGET_INACTIVE")) else
    if (is.null(TGE$v)) NA_real_ else unname(TGE$v[["Z0_share"]])
  tsrc <- if (nzchar(Sys.getenv("TARGET_INACTIVE"))) "TARGET_INACTIVE, set explicitly" else TGE$kind
  fitted_inactive <- 1 - hp
  add("  all-inactive share: fitted %.4f | target %s (%s) | floor_usd = %s",
      fitted_inactive, if (is.finite(TARGET_INACTIVE)) sprintf("%.4f", TARGET_INACTIVE) else "--", tsrc,
      format(attr(H, "floor_usd") %||% NA))
  if (!is.finite(TARGET_INACTIVE)) {
    flag("no all-inactive target for this panel, so the fitted share %.4f was NOT checked (%s)",
         fitted_inactive, TGE$source)
  } else if (abs(fitted_inactive - TARGET_INACTIVE) > 0.01) {
    flag("the fitted all-inactive share is %.4f, not the target %.4f (%s)",
         fitted_inactive, TARGET_INACTIVE, tsrc)
    add("    The construction gate runs with the $1 leg floor OFF (41,086 and the")
    add("    tab:streams counts are RAW positive-cell counts) while the FITS run on")
    add("    the panel as saved. If floor_usd > 0 the two populations differ and")
    add("    this gap is the cost of that convention -- it is a decision to make,")
    add("    not a defect to tune away. Re-run with FLOOR_USD=0 to see it close.")
  }
  if (abs(HEAD$q_S - id$q_S) > 0.03)
    flag("fitted q_S %.4f is far from the model-free %.4f", HEAD$q_S, id$q_S)
}

# ---- A2 throughput curves --------------------------------------------------
if (!is.null(fits$A2)) {
  add(""); add("=== A2: throughput curves (dollars) ===")
  g2 <- do.call(rbind, lapply(ASSETS, function(a) { d <- grid; d$asset <- a; d }))
  g2$asset <- factor(g2$asset, levels = ASSETS)
  # THE THROUGHPUT PATH IS THE POPULATION MEDIAN, NOT THE MEAN, and that is a
  # deliberate departure from what A1/A4 do.
  #
  # For a probability, the population AVERAGE is the quantity of interest -- q_S
  # is a share of wallet-weeks -- so those curves are marginalised. For a
  # log-link dollar amount the mean is E[exp(eta+u)] = exp(eta + sd^2/2), and at
  # A2's stablecoin sd of 5.2 that multiplier is ~8e5: the fitted mean path came
  # out at $126 BILLION a week against a headline median of $11.9M. That number
  # is real arithmetic on a lognormal whose mean is carried by a vanishing
  # fraction of astronomically large draws, and it is not a throughput anybody
  # would quote.
  #
  # exp() is monotone and median(u) = 0, so exp(eta) IS the population MEDIAN --
  # which is also what the headline reports ("median over active cells"). So the
  # median path is primary and the mean is emitted beside it as a diagnostic, so
  # the tail-dominance is visible rather than hidden by the choice.
  et2 <- pred_safe(fits$A2, g2, "link")
  sdA <- re_sd_of(fits$A2, "wallet_episode")
  ma <- exp(et2) * 1e6                     # population MEDIAN path
  ma_pop <- ma
  ma_mean <- numeric(length(et2))
  for (a_ in ASSETS) {
    k <- g2$asset == a_
    ma_mean[k] <- marg_logmean(et2[k], re_sd_lookup(sdA, a_)) * 1e6
  }
  for (a_ in ASSETS) {
    sda <- re_sd_lookup(sdA, a_)
    if (is.finite(sda) && sda > 2)
      add("  %s RE sd %.3f: the lognormal MEAN path is %.3g x the median -- median used",
          a_, sda, exp(sda^2 / 2))
  }
  add("  RE sd by asset: %s", paste(sprintf("%s %.3f", ASSETS,
      vapply(ASSETS, function(a_) re_sd_lookup(sdA, a_), numeric(1))), collapse = " | "))
  CURVES$throughput <- data.frame(week = rep(seq_len(NW), times = length(ASSETS)),
                                  asset = rep(ASSETS, each = NW),
                                  E_A_median = ma, E_A_pop = ma_pop,
                                  E_A_mean = ma_mean, stringsAsFactors = FALSE)
  for (a in ASSETS) {
    v <- ma[g2$asset == a]   # population-average path
    add("  %-12s week 1 $%s | week %d $%s", a,
        format(round(v[1]), big.mark = ","), NW, format(round(v[NW]), big.mark = ","))
  }
  TH <- attach_bases(asset_long(H, H[, c("wallet_episode","t_num","tenure","ETHPRICE_z","T6MFF_z","role")],
                   "throughput", EPS), BS)
  TH$amount_millions <- TH$value / 1e6
  fvp <- pred_safe(fits$A2, TH, "response", reform = NA)   * 1e6
  fvc <- pred_safe(fits$A2, TH, "response", reform = NULL) * 1e6
  for (a in ASSETS) {
    k <- TH$asset == a
    HEAD[[paste0("median_E_A_", a, "_cond")]] <- median(fvc[k], na.rm = TRUE)
    HEAD[[paste0("median_E_A_", a, "_pop")]]  <- median(fvp[k], na.rm = TRUE)
    add("  %-12s median over active cells: E[A|H=1] $%s (per-cell, with wallet effect)",
        a, format(round(median(fvc[k], na.rm = TRUE)), big.mark = ","))
    add("  %-12s                            $%s (population-typical, u = 0)",
        "", format(round(median(fvp[k], na.rm = TRUE)), big.mark = ","))
  }
  HEAD$.E_A_S_cells <- fvc[TH$asset == "Stablecoin"]
}

# ---- A3 magnitude ----------------------------------------------------------
if (!is.null(fits$A3)) {
  add(""); add("=== A3: stablecoin imbalance magnitude ===")
  ob <- tryCatch(ordbeta_parts(fits$A3), error = function(e) NULL)
  if (is.null(ob)) flag("could not read the ordered-beta cutpoints from A3")
  else {
    add("  psi- %.4f | psi+ %.4f | phi %.4f", ob$psi[1], ob$psi[2], ob$phi)
    eta_g <- pred_safe(fits$A3, grid, "link")
    sdM <- re_sd_of(fits$A3, "wallet_episode")
    sdM <- if (is.null(sdM)) NA_real_ else unname(sdM[1])
    gq <- gh_nodes(sdM)
    add("  RE sd %.3f -- magnitude curves marginalised over it", sdM)
    cv <- t(vapply(seq_len(NW), function(i) {
      q <- ordbeta_quantities(eta_g[i] + gq$z, ob$psi, ob$phi,
                              thresholds = 0.1, w = gq$w)
      c(Pr0 = q$Pr0, Pr1 = q$Pr1, Pr_lt_0.1 = q$Pr_lt_0.1, median = q$median, Emean = q$Emean)
    }, numeric(5)))
    CURVES$magnitude <- data.frame(week = seq_len(NW), cv, stringsAsFactors = FALSE)
    add("  week 1  Pr(M=0) %.4f | Pr(M<0.1) %.4f | median %.4f",
        cv[1,"Pr0"], cv[1,"Pr_lt_0.1"], cv[1,"median"])
    add("  week %d Pr(M=0) %.4f | Pr(M<0.1) %.4f | median %.4f", NW,
        cv[NW,"Pr0"], cv[NW,"Pr_lt_0.1"], cv[NW,"median"])
    MG <- attach_bases(asset_long(H, H[, c("wallet_episode","t_num","tenure","ETHPRICE_z","T6MFF_z","role")],
                     "magnitude", EPS), BS)
    MG <- MG[MG$asset == "Stablecoin", , drop = FALSE]
    eta_c <- pred_safe(fits$A3, MG, "link", reform = NULL)
    qq <- ordbeta_quantities(eta_c[is.finite(eta_c)], ob$psi, ob$phi, thresholds = 0.1)
    HEAD$Pr_M_S_0 <- qq$Pr0; HEAD$Pr_M_S_1 <- qq$Pr1
    HEAD$Pr_M_S_lt_0.1 <- qq$Pr_lt_0.1; HEAD$median_M_S <- qq$median
    HEAD$E_M_S <- qq$Emean
    HEAD$.E_M_given <- qq$E_given_gt_eps; HEAD$.Pr_gt_eps <- qq$Pr_gt_eps
    add("  headline (over H_S cells): Pr(M=0) %.4f | Pr(M<0.1) %.4f | median %.4f | Pr(M=1) %.4f",
        qq$Pr0, qq$Pr_lt_0.1, qq$median, qq$Pr1)
    add("  descriptive on the same cells: median %.4f | share < 0.1 %.4f",
        median(MG$value, na.rm = TRUE), mean(MG$value < 0.1, na.rm = TRUE))
    if (abs(qq$median - median(MG$value, na.rm = TRUE)) > 0.02)
      flag("fitted median M_S %.4f is far from the descriptive %.4f",
           qq$median, median(MG$value, na.rm = TRUE))
    if (abs(qq$Pr_lt_0.1 - mean(MG$value < 0.1, na.rm = TRUE)) > 0.05)
      flag("fitted Pr(M_S<0.1) %.4f is far from the descriptive %.4f",
           qq$Pr_lt_0.1, mean(MG$value < 0.1, na.rm = TRUE))
  }
}

# ---- A4 direction ----------------------------------------------------------
if (!is.null(fits$A4)) {
  add(""); add("=== A4: stablecoin direction ===")
  gd <- grid; gd$M_S <- median(H$M_S, na.rm = TRUE)
  etd <- pred_safe(fits$A4, gd, "link")
  sdD <- re_sd_of(fits$A4, "wallet_episode")
  sdD <- if (is.null(sdD)) NA_real_ else unname(sdD[1])
  pd <- marg_prob(etd, sdD); pd_pop <- plogis(etd)
  add("  RE sd %.3f -- direction curve marginalised over it", sdD)
  CURVES$direction <- data.frame(week = seq_len(NW), Pr_D_S = pd,
                                 Pr_D_S_pop = pd_pop, stringsAsFactors = FALSE)
  add("  week 1 Pr(D_S=1) %.4f | week %d %.4f", pd[1], NW, pd[NW])
  DR <- attach_bases(asset_long(H, H[, c("wallet_episode","t_num","tenure","ETHPRICE_z","T6MFF_z","role")],
                   "direction", EPS), BS)
  DR <- DR[DR$asset == "Stablecoin", , drop = FALSE]
  key <- paste(H$wallet_episode, H$t_num)
  DR$M_S <- H$M_S[match(paste(DR$wallet_episode, DR$t_num), key)]
  fvd <- pred_safe(fits$A4, DR, "response", reform = NULL)
  HEAD$Pr_D_S <- mean(fvd, na.rm = TRUE)
  add("  headline Pr(D_S=1 | M_S>eps) %.4f | descriptive %.4f",
      HEAD$Pr_D_S, mean(DR$value, na.rm = TRUE))
}

# ---- derived quantities ----------------------------------------------------
add(""); add("=== derived stablecoin quantities ===")
if (!is.null(HEAD$.E_A_S_cells) && !is.null(HEAD$E_M_S)) {
  EA <- mean(HEAD$.E_A_S_cells, na.rm = TRUE)
  HEAD$E_A_S_balanced <- EA * (1 - HEAD$E_M_S)
  add("  E[A_S(1-M_S)|H_S=1] = %s", format(round(HEAD$E_A_S_balanced), big.mark = ","))
  add("    formed as E[A_S] * (1 - E[M_S]). A2 and A3 are SEPARATE fits, so this")
  add("    assumes A and M are conditionally independent given the covariates.")
  add("    That is a modelling assumption, not an identity -- do not report it as one.")
  if (!is.null(HEAD$Pr_D_S)) {
    EI <- expected_I(HEAD$Pr_D_S, HEAD$.E_M_given, HEAD$.Pr_gt_eps)
    HEAD$E_I_S <- EI
    HEAD$E_A_S_signed <- EA * EI
    add("  E[I_S]              = %+.5f  = (2*%.4f - 1) * %.4f * %.4f",
        EI, HEAD$Pr_D_S, HEAD$.E_M_given, HEAD$.Pr_gt_eps)
    add("  E[A_S I_S|H_S=1]    = %s", format(round(HEAD$E_A_S_signed), big.mark = ","))
  }
} else add("  skipped: A2 and A3 are both required")

# ---- role contrasts --------------------------------------------------------
add(""); add("=== role contrasts (reference = %s) ===", ref_lvl)
RC <- list()
for (tag in names(fits)) {
  m <- fits[[tag]]
  cf <- tryCatch(summary(m)$coefficients$cond, error = function(e) NULL)
  if (is.null(cf)) next
  k <- grep("role", rownames(cf))
  if (!length(k)) next
  RC[[length(RC)+1L]] <- data.frame(fit = tag, parameter = rownames(cf)[k],
    estimate = cf[k, 1], se = cf[k, 2],
    lo = cf[k, 1] - 1.96 * cf[k, 2], hi = cf[k, 1] + 1.96 * cf[k, 2],
    stringsAsFactors = FALSE)
  add("  %s: %d role terms", tag, length(k))
}
if (length(RC)) {
  RCD <- do.call(rbind, RC)
  write.csv(RCD, file.path(OUT, "hier_role_contrasts.csv"), row.names = FALSE)
  add("  wrote %d role contrasts", nrow(RCD))
} else add("  none found")

# ---- write it out ----------------------------------------------------------
for (nm in names(CURVES))
  write.csv(CURVES[[nm]], file.path(OUT, sprintf("hier_curve_%s.csv", nm)), row.names = FALSE)
hh <- HEAD[!startsWith(names(HEAD), ".")]
HD <- data.frame(quantity = names(hh), value = unlist(hh, use.names = FALSE),
                 stringsAsFactors = FALSE)
write.csv(HD, file.path(OUT, "hier_headline.csv"), row.names = FALSE)
add(""); add("=== tab:hier_headline ===")
for (i in seq_len(nrow(HD)))
  add("  %-28s %s", HD$quantity[i],
      if (abs(HD$value[i]) > 1000) format(round(HD$value[i]), big.mark = ",")
      else sprintf("%.5f", HD$value[i]))

add("")
if (length(viol)) {
  add("=== %d VIOLATION(S) -- reported, not suppressed ===", length(viol))
  for (v in viol) add("  * %s", v)
} else add("=== no violations ===")
add("")
add("Curves are population-level at the reference covariate setting; headline")
add("numbers are fitted over the actual cells. _pop and _cond are the u = 0 and")
add("wallet-effect-included versions and are NOT interchangeable.")
add("Labels map to inflow / outflow at the emission layer; identifiers unchanged.")
writeLines(L, file.path(OUT, "hier_emit_report.txt"))
cat("\nwrote hier_curve_*.csv, hier_headline.csv, hier_role_contrasts.csv,\n")
cat("      hier_emit_report.txt to", OUT, "\n")
