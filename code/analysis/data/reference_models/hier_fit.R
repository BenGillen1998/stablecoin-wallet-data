#!/usr/bin/env Rscript
# ============================================================
# hier_fit.R -- TASK A, FITS A1-A4 on the constructed hierarchy panel.
#
#   Rscript hier_fit.R
#   Env: HIER_PANEL (hier_panel.rds), OUT_DIR_A, DF_CAL [10], DF_TEN [6],
#        EPS [inherited from the panel], FITS [A1,A2,A3,A4], TENURE_SENS [0]
#
# ---------------------------------------------------------------------------
# FOUR FITS, ONE BASIS. A1 is fit on every wallet-week (and on the sub-rows
# where each later stage's decision is faced), A2 on positive cells, A3 on
# H_S == 1 cells, A4 on M_S > eps cells. Those are four different subsets, and
# ns() puts its knots at quantiles of whatever it is handed -- so the bases are
# built ONCE from the whole panel in hier_fit_lib.R and handed to all four. Left
# to itself each fit would sit on its own calendar basis and the emitted curves
# could not be read against one another.
#
# WHAT EACH FIT IS, verbatim from the spec:
#   A1  y ~ 0 + stage + stage:ns10(week) + stage:ETHPRICE_z + stage:T6MFF_z
#           + stage:role + us(0 + stage | wallet_episode),  binomial(logit)
#   A2  amount_millions ~ 0 + asset + asset:ns10(week) + asset:ns6(tenure)
#           + asset:ETHPRICE_z + asset:T6MFF_z + asset:role
#           + us(0 + asset | wallet_episode), disp ~ 0 + asset, Gamma(log)
#   A3  M_S ~ ns10 + ns6 + ETHPRICE_z + T6MFF_z + log_amount_c + role
#           + (1 | wallet_episode),  ordbeta(logit)
#   A4  D_S ~ ns10 + ns6 + ETHPRICE_z + T6MFF_z + log_amount_c + M_S + role
#           + (1 | wallet_episode),  binomial(logit)
#
# CURVES ARE POPULATION-LEVEL (re.form = NA); HEADLINE NUMBERS ARE FITTED MEANS
# OVER ACTUAL CELLS. These are different objects and the spec asks for both: the
# 260-week curves hold the other covariates at their reference setting so the
# calendar shape is readable, while p / q_S / q_E / rho in tab:hier_headline are
# "fitted mean over wallet-weeks", i.e. averaged over the cells as they are.
# Reporting one as the other would silently reweight every headline number.
#
# NOTHING IS QUOTABLE FROM A FIT THAT DID NOT CONVERGE. Each fit's pdHess, conv
# code and max|grad| are reported and judged against the HOUSE bar (1.0; the
# paper's own primary sits at 0.3544). A failing fit still prints its numbers --
# suppressing them would hide the diagnosis -- under an explicit banner.
# ============================================================

suppressMessages({ library(glmmTMB); library(splines) })
`%||%` <- function(a, b) {
  if (is.null(a)) return(b)
  if (is.character(a) && length(a) == 1L && (is.na(a) || !nzchar(a))) return(b)
  a
}
PANEL <- Sys.getenv("HIER_PANEL") %||% "hier_panel.rds"
OUT   <- Sys.getenv("OUT_DIR_A")  %||% dirname(normalizePath(PANEL, mustWork = FALSE))
DF_CAL <- as.integer(Sys.getenv("DF_CAL") %||% "10")
DF_TEN <- as.integer(Sys.getenv("DF_TEN") %||% "6")
WHICH <- strsplit(Sys.getenv("FITS") %||% "A1,A2,A3,A4", ",")[[1]]
TEN_SENS <- identical(Sys.getenv("TENURE_SENS"), "1")
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
for (f in c("hier_lib.R", "hier_fit_lib.R"))
  if (!file.exists(f)) stop("missing ", f, " beside this script")
source("hier_lib.R"); source("hier_fit_lib.R")

L <- character(0); viol <- character(0)
add  <- function(fmt, ...) { l <- sprintf(fmt, ...); cat(l, "\n"); L <<- c(L, l) }
flag <- function(fmt, ...) { m <- sprintf(fmt, ...); viol <<- c(viol, m); add("  ** %s", m) }
stamp <- function(m) cat(sprintf("[%s] %s\n", format(Sys.time(), "%H:%M:%S"), m))

add("hier_fit.R (task A, fits A1-A4) run on %s", format(Sys.time()))
for (s in c("hier_fit.R", "hier_fit_lib.R", "hier_lib.R"))
  if (file.exists(s)) add("script : %-16s md5 %s", s, tools::md5sum(s))
add("slurm  : job %s", Sys.getenv("SLURM_JOB_ID", "n/a"))

if (!file.exists(PANEL)) stop("no constructed panel at ", PANEL, " -- run hier_build.R first")
H <- readRDS(PANEL)
EPS <- attr(H, "eps") %||% 1e-6
add("panel  : %s | %d wallet-weeks | eps %.3g | $ floor %.2f | source md5 %s",
    PANEL, nrow(H), EPS, attr(H, "floor_usd") %||% NA, attr(H, "panel_md5") %||% "n/a")
add("balance: %s", attr(H, "balance_rule") %||%
      "not recorded -- a pre-2026-09-15 panel: A3's zero class is M_S == 0 exactly, A4 drops M_S <= eps")
add("bases  : calendar %d df, tenure %d df -- FROZEN on the full panel", DF_CAL, DF_TEN)
BS <- build_bases(H, DF_CAL, DF_TEN)
add("         calendar interior knots: %s", paste(round(BS$cal$knots, 1), collapse = ", "))

KEYS <- c("wallet_episode", "t_num", "tenure", "ETHPRICE_z", "T6MFF_z", "role")
FITS <- list(); HEALTH <- list(); PARAM <- list()

record <- function(tag, m, group = NULL) {
  h <- fit_health(m, tag); v <- fit_verdict(h)
  HEALTH[[tag]] <<- c(h, ok = v$ok, msg = v$msg)
  add("  %-3s pdHess %-5s conv %-3s max|grad| %-9.4g AIC %-14.3f n %d",
      tag, h$pdHess, ifelse(is.na(h$conv), "NA", h$conv), h$max_grad, h$aic, h$nobs)
  if (!v$ok) {
    flag("%s did not converge (%s) -- its quantities are NOT quotable", tag, v$msg)
    add("    *** %s's numbers below are printed for diagnosis, not as results.", tag)
  }
  fx <- fixef(m)
  for (cmp in names(fx)) if (length(fx[[cmp]]))
    PARAM[[length(PARAM)+1L]] <<- data.frame(fit = tag, component = cmp,
      parameter = names(fx[[cmp]]), estimate = unname(fx[[cmp]]), stringsAsFactors = FALSE)
  if (!is.null(group)) {
    w <- re_block_wald_n(m, group)
    if (!is.null(w$est)) {
      nm <- re_block_names(w$order)
      write.csv(data.frame(fit = tag, parameter = nm, estimate = w$est, se = w$se,
                           note = w$note, stringsAsFactors = FALSE),
                file.path(OUT, sprintf("%s_sigma.csv", tolower(tag))), row.names = FALSE)
      add("    Sigma (%s): %s", w$note,
          paste(sprintf("%s %.3f", nm, w$est), collapse = " | "))
    }
  }
  invisible(NULL)
}

# ---- A1 participation ------------------------------------------------------
if ("A1" %in% WHICH) {
  stamp("A1 participation ...")
  PL <- attach_bases(participation_long(H, H[, KEYS, drop = FALSE]), BS)
  add(""); add("=== A1 participation (one binomial, long by stage) ===")
  for (s in STAGES) add("  %-22s %7d rows | mean y %.4f", s,
                        sum(PL$stage == s), mean(PL$y[PL$stage == s]))
  r1 <- paste("y ~ 0 + stage + stage:CAL + stage:ETHPRICE_z +",
              "stage:T6MFF_z + stage:role + us(0 + stage | wallet_episode)")
  if (TEN_SENS) r1 <- paste(r1, "+ stage:TEN")
  m1 <- tryCatch(suppressWarnings(fit_in_frame(r1, PL, BS, family = binomial(),
           control = glmmTMBControl(optCtrl = list(iter.max = 10000, eval.max = 10000)))),
         error = function(e) e)
  if (inherits(m1, "error")) flag("A1 ERRORED: %s", conditionMessage(m1))
  else { record("A1", m1, "wallet_episode"); FITS$A1 <- m1 }
}

# ---- A2 throughput ---------------------------------------------------------
if ("A2" %in% WHICH) {
  stamp("A2 throughput ...")
  TH <- attach_bases(asset_long(H, H[, KEYS, drop = FALSE], "throughput", EPS), BS)
  TH$amount_millions <- TH$value / 1e6
  add(""); add("=== A2 throughput (one Gamma, long by asset, positive cells) ===")
  for (a in ASSETS) add("  %-12s %7d cells | median $%s", a, sum(TH$asset == a),
                        format(round(median(TH$value[TH$asset == a])), big.mark = ","))
  r2 <- paste("amount_millions ~ 0 + asset + asset:CAL +",
              "asset:TEN + asset:ETHPRICE_z + asset:T6MFF_z +",
              "asset:role + us(0 + asset | wallet_episode)")
  m2 <- tryCatch(suppressWarnings(fit_in_frame(r2, TH, BS, disp_rhs = "~ 0 + asset",
           family = Gamma(link = "log"),
           control = glmmTMBControl(optCtrl = list(iter.max = 10000, eval.max = 10000)))),
         error = function(e) e)
  if (inherits(m2, "error")) flag("A2 ERRORED: %s", conditionMessage(m2))
  else { record("A2", m2, "wallet_episode"); FITS$A2 <- m2 }
}

# ---- A3 stablecoin imbalance magnitude ------------------------------------
if ("A3" %in% WHICH) {
  stamp("A3 imbalance magnitude ...")
  MG <- attach_bases(asset_long(H, H[, KEYS, drop = FALSE], "magnitude", EPS), BS)
  MG <- MG[MG$asset == "Stablecoin", , drop = FALSE]
  add(""); add("=== A3 stablecoin imbalance magnitude (ordered beta, H_S == 1) ===")
  add("  %d cells | M_S == 0 %.2f%% | M_S == 1 %.2f%% | median %.4f",
      nrow(MG), 100*mean(MG$value == 0), 100*mean(MG$value == 1), median(MG$value))
  r3 <- paste("value ~ CAL + TEN + ETHPRICE_z +",
              "T6MFF_z + log_amount_c + role + (1 | wallet_episode)")
  m3 <- tryCatch(suppressWarnings(fit_in_frame(r3, MG, BS, family = ordbeta(link = "logit"),
           control = glmmTMBControl(optCtrl = list(iter.max = 10000, eval.max = 10000)))),
         error = function(e) e)
  if (inherits(m3, "error")) flag("A3 ERRORED: %s", conditionMessage(m3))
  else {
    record("A3", m3, "wallet_episode"); FITS$A3 <- m3; FITS$A3_data <- MG
    ob <- tryCatch(ordbeta_parts(m3), error = function(e) NULL)
    if (!is.null(ob)) {
      add("  ordered-beta cutpoints psi- %.4f | psi+ %.4f | phi %.4f",
          ob$psi[1], ob$psi[2], ob$phi)
      write.csv(data.frame(parameter = c("psi_minus","psi_plus","phi"),
                           estimate = c(ob$psi[1], ob$psi[2], ob$phi)),
                file.path(OUT, "a3_ordbeta_parts.csv"), row.names = FALSE)
    }
  }
}

# ---- A4 stablecoin direction ----------------------------------------------
if ("A4" %in% WHICH) {
  stamp("A4 direction ...")
  DR <- attach_bases(asset_long(H, H[, KEYS, drop = FALSE], "direction", EPS), BS)
  DR <- DR[DR$asset == "Stablecoin", , drop = FALSE]
  # M_S is a PREDICTOR here, so it must be carried onto the direction rows
  key <- paste(H$wallet_episode, H$t_num)
  DR$M_S <- H$M_S[match(paste(DR$wallet_episode, DR$t_num), key)]
  add(""); add("=== A4 stablecoin direction (binomial, M_S > eps) ===")
  add("  %d cells | Pr(D_S = 1) raw %.4f", nrow(DR), mean(DR$value))
  r4 <- paste("value ~ CAL + TEN + ETHPRICE_z +",
              "T6MFF_z + log_amount_c + M_S + role + (1 | wallet_episode)")
  m4 <- tryCatch(suppressWarnings(fit_in_frame(r4, DR, BS, family = binomial(),
           control = glmmTMBControl(optCtrl = list(iter.max = 10000, eval.max = 10000)))),
         error = function(e) e)
  if (inherits(m4, "error")) flag("A4 ERRORED: %s", conditionMessage(m4))
  else { record("A4", m4, "wallet_episode"); FITS$A4 <- m4; FITS$A4_data <- DR }
}

# ---- emissions -------------------------------------------------------------
if (length(PARAM))
  write.csv(do.call(rbind, PARAM), file.path(OUT, "hier_param_points.csv"), row.names = FALSE)
if (length(HEALTH)) {
  hd <- do.call(rbind, lapply(names(HEALTH), function(k) {
    h <- HEALTH[[k]]
    data.frame(fit = k, pdHess = h$pdHess, conv = h$conv, max_grad = h$max_grad,
               aic = h$aic, nobs = h$nobs, converged = h$ok, note = h$msg,
               stringsAsFactors = FALSE) }))
  write.csv(hd, file.path(OUT, "hier_fit_health.csv"), row.names = FALSE)
}
saveRDS(list(fits = FITS[intersect(names(FITS), c("A1","A2","A3","A4"))],
             bases = BS, eps = EPS),
        file.path(OUT, "hier_fits.rds"))

add("")
if (length(viol)) {
  add("=== %d VIOLATION(S) -- reported, not suppressed ===", length(viol))
  for (v in viol) add("  * %s", v)
} else add("=== no violations: every fit converged by the house bar ===")
add("")
add("Curves are population-level; headline numbers are fitted means over cells.")
add("Labels map to inflow / outflow at the emission layer only; the driver")
add("identifiers in these CSVs are unchanged.")
writeLines(L, file.path(OUT, "hier_fit_report.txt"))
cat("\nwrote hier_fits.rds, hier_param_points.csv, hier_fit_health.csv,\n")
cat("      a*_sigma.csv, a3_ordbeta_parts.csv, hier_fit_report.txt to", OUT, "\n")
