#!/usr/bin/env Rscript
# ============================================================
# hier_events.R -- TASK A5. Refits A1-A4 with the six FROZEN event windows as
# stage-/asset-specific indicators, and emits tab:hier_events.
#
#   Rscript hier_events.R
#   Env: HIER_PANEL, OUT_DIR_A, DF_CAL [10], DF_TEN [6], EVENT_WINDOWS
#
# ---------------------------------------------------------------------------
# THE WINDOWS ARE FROZEN AND ARE NOT RE-DERIVED. event_windows.R is asserted by
# md5 (10e2eed86a7d1710899f621ed3eb3b3c) before anything is built from it, and
# the week-to-t_num mapping it carries is re-checked here against its own
# week_to_t(): t_lo must equal week_to_t(window_start) and t_hi must equal
# week_to_t(window_end) for all six. A window silently off by one week would
# move an event onto neighbouring weeks and still fit perfectly.
#
# NO ROLE-BY-EVENT AND NO ROLE-BY-TIME. Both are thesis material and are
# explicitly out of scope for this paper, so the event terms enter only as
# stage-specific (A1) or asset-specific (A2) main shifts, and as plain shifts in
# the stablecoin-only A3 and A4.
#
# TWO WINDOWS ARE NOT LIKE THE OTHERS, and the report says so rather than
# leaving them to be read as ordinary shocks:
#   E4 (The Merge) is a PRE-REGISTERED PLACEBO. Its shift is expected to be
#      null; a large one is a finding about the design, not about the Merge.
#   E2 (Cycle peak) is a ONE-WEEK ANCHOR for before/after contrasts, not a
#      shock window. A single week carries very little information and its
#      interval will be correspondingly wide.
#
# BANDS. This script emits POINT estimates with Wald intervals. The joint sup-t
# bands over the 18 stablecoin event coefficients (delta_A_S, delta_M_S,
# delta_D_S x 6 windows) come from the task-B bootstrap; the emitted CSV carries
# empty band columns for B to fill, so the two never disagree about shape.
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
EWF <- Sys.getenv("EVENT_WINDOWS") %||% "event_windows.R"
EW_MD5 <- "10e2eed86a7d1710899f621ed3eb3b3c"
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
for (f in c("hier_lib.R", "hier_fit_lib.R"))
  if (!file.exists(f)) stop("missing ", f, " beside this script")
source("hier_lib.R"); source("hier_fit_lib.R")

L <- character(0); viol <- character(0)
add  <- function(fmt, ...) { l <- sprintf(fmt, ...); cat(l, "\n"); L <<- c(L, l) }
flag <- function(fmt, ...) { m <- sprintf(fmt, ...); viol <<- c(viol, m); add("  ** %s", m) }
stamp <- function(m) cat(sprintf("[%s] %s\n", format(Sys.time(), "%H:%M:%S"), m))

add("hier_events.R (task A5) run on %s", format(Sys.time()))
for (s in c("hier_events.R", "hier_fit_lib.R", "hier_lib.R"))
  if (file.exists(s)) add("script : %-16s md5 %s", s, tools::md5sum(s))
add("slurm  : job %s", Sys.getenv("SLURM_JOB_ID", "n/a"))

# ---- the frozen windows ----------------------------------------------------
add(""); add("=== frozen event windows ===")
if (!file.exists(EWF)) stop("missing ", EWF, " -- copy event_windows.R from event_program/")
got <- unname(tools::md5sum(EWF))
add("  %s md5 %s | EXPECT %s -> %s", basename(EWF), got, EW_MD5,
    if (identical(got, EW_MD5)) "MATCH" else "** MISMATCH **")
if (!identical(got, EW_MD5))
  stop("event_windows.R is not the frozen 2026-08-03 file. Refusing: the windows are pre-specified.")
source(EWF)
EF <- EVENTS_FORMAL
# the mapping assertion: a window off by one week fits perfectly and is wrong
bad <- which(week_to_t(EF$window_start) != EF$t_lo | week_to_t(EF$window_end) != EF$t_hi)
if (length(bad))
  stop(sprintf("window-to-t_num mapping is inconsistent for %s", paste(EF$id[bad], collapse = ", ")))
add("  window-to-t_num mapping verified for all %d windows", nrow(EF))
for (i in seq_len(nrow(EF)))
  add("  %-3s %-22s t %3d..%-3d (%s)%s", EF$id[i], EF$label[i], EF$t_lo[i], EF$t_hi[i],
      format(EF$window_start[i]),
      if (EF$placebo[i]) "  [PRE-REGISTERED PLACEBO]" else
      if (EF$anchor[i]) "  [one-week anchor, not a shock window]" else "")

H <- readRDS(PANEL)
EPS <- attr(H, "eps") %||% 1e-6
BS <- build_bases(H, DF_CAL, DF_TEN)
add(""); add("panel  : %d wallet-weeks | eps %.3g", nrow(H), EPS)
add("balance: %s", attr(H, "balance_rule") %||%
      "not recorded -- a pre-2026-09-15 panel: A3's zero class is M_S == 0 exactly, A4 drops M_S <= eps")

# event indicator matrix, one column per window
mk_ev <- function(t) {
  M <- vapply(seq_len(nrow(EF)), function(i) as.numeric(t >= EF$t_lo[i] & t <= EF$t_hi[i]),
              numeric(length(t)))
  colnames(M) <- EF$id; M
}
H$EV <- mk_ev(H$t_num)
add("  cells inside each window: %s",
    paste(sprintf("%s %d", EF$id, colSums(H$EV)), collapse = " | "))
if (any(colSums(H$EV) == 0)) flag("some window contains NO cells -- check the panel's week range")

KEYS <- c("wallet_episode", "t_num", "tenure", "ETHPRICE_z", "T6MFF_z", "role")
carry_ev <- function(df) { df$EV <- mk_ev(df$t_num); df }

FITS <- list(); SH <- list()
record <- function(tag, m) {
  h <- fit_health(m, tag); v <- fit_verdict(h)
  add("  %-3s pdHess %-5s conv %-3s max|grad| %-9.4g AIC %.3f",
      tag, h$pdHess, ifelse(is.na(h$conv), "NA", h$conv), h$max_grad, h$aic)
  if (!v$ok) flag("%s(events) did not converge (%s) -- its shifts are NOT quotable", tag, v$msg)
  invisible(v$ok)
}
grab <- function(m, tag, what) {
  cf <- tryCatch(summary(m)$coefficients$cond, error = function(e) NULL)
  if (is.null(cf)) return(NULL)
  k <- grep("EV", rownames(cf))
  if (!length(k)) return(NULL)
  data.frame(fit = tag, shift = what, term = rownames(cf)[k],
             estimate = cf[k, 1], se = cf[k, 2],
             wald_lo = cf[k, 1] - 1.96 * cf[k, 2], wald_hi = cf[k, 1] + 1.96 * cf[k, 2],
             supt_lo = NA_real_, supt_hi = NA_real_, c_joint = NA_real_,
             stringsAsFactors = FALSE)
}

# ---- A1 with stage-specific windows ---------------------------------------
stamp("A1 + events ...")
PL <- attach_bases(carry_ev(participation_long(H, H[, KEYS, drop = FALSE])), BS)
add(""); add("=== A1 + events (stage-specific shifts) ===")
r1 <- paste("y ~ 0 + stage + stage:CAL + stage:ETHPRICE_z + stage:T6MFF_z +",
            "stage:role + stage:EV + us(0 + stage | wallet_episode)")
m1 <- tryCatch(suppressWarnings(fit_in_frame(r1, PL, BS, family = binomial(),
         control = glmmTMBControl(optCtrl = list(iter.max = 10000, eval.max = 10000)))),
       error = function(e) e)
if (inherits(m1, "error")) { flag("A1(events) ERRORED: %s", conditionMessage(m1))
} else { record("A1", m1); FITS$A1 <- m1; SH$A1 <- grab(m1, "A1", "participation") }

# ---- A2 with asset-specific windows ---------------------------------------
stamp("A2 + events ...")
TH <- attach_bases(carry_ev(asset_long(H, H[, KEYS, drop = FALSE], "throughput", EPS)), BS)
TH$amount_millions <- TH$value / 1e6
add(""); add("=== A2 + events (asset-specific shifts) ===")
r2 <- paste("amount_millions ~ 0 + asset + asset:CAL + asset:TEN + asset:ETHPRICE_z +",
            "asset:T6MFF_z + asset:role + asset:EV + us(0 + asset | wallet_episode)")
m2 <- tryCatch(suppressWarnings(fit_in_frame(r2, TH, BS, disp_rhs = "~ 0 + asset",
         family = Gamma(link = "log"),
         control = glmmTMBControl(optCtrl = list(iter.max = 10000, eval.max = 10000)))),
       error = function(e) e)
if (inherits(m2, "error")) { flag("A2(events) ERRORED: %s", conditionMessage(m2))
} else { record("A2", m2); FITS$A2 <- m2; SH$A2 <- grab(m2, "A2", "delta_A") }

# ---- A3 / A4, stablecoin only ---------------------------------------------
stamp("A3 + events ...")
MG <- attach_bases(carry_ev(asset_long(H, H[, KEYS, drop = FALSE], "magnitude", EPS)), BS)
MG <- MG[MG$asset == "Stablecoin", , drop = FALSE]
add(""); add("=== A3 + events (stablecoin magnitude) ===")
r3 <- paste("value ~ CAL + TEN + ETHPRICE_z + T6MFF_z + log_amount_c + role + EV +",
            "(1 | wallet_episode)")
m3 <- tryCatch(suppressWarnings(fit_in_frame(r3, MG, BS, family = ordbeta(link = "logit"),
         control = glmmTMBControl(optCtrl = list(iter.max = 10000, eval.max = 10000)))),
       error = function(e) e)
if (inherits(m3, "error")) { flag("A3(events) ERRORED: %s", conditionMessage(m3))
} else { record("A3", m3); FITS$A3 <- m3; SH$A3 <- grab(m3, "A3", "delta_M_S") }

stamp("A4 + events ...")
DR <- attach_bases(carry_ev(asset_long(H, H[, KEYS, drop = FALSE], "direction", EPS)), BS)
DR <- DR[DR$asset == "Stablecoin", , drop = FALSE]
key <- paste(H$wallet_episode, H$t_num)
DR$M_S <- H$M_S[match(paste(DR$wallet_episode, DR$t_num), key)]
add(""); add("=== A4 + events (stablecoin direction) ===")
r4 <- paste("value ~ CAL + TEN + ETHPRICE_z + T6MFF_z + log_amount_c + M_S + role + EV +",
            "(1 | wallet_episode)")
m4 <- tryCatch(suppressWarnings(fit_in_frame(r4, DR, BS, family = binomial(),
         control = glmmTMBControl(optCtrl = list(iter.max = 10000, eval.max = 10000)))),
       error = function(e) e)
if (inherits(m4, "error")) { flag("A4(events) ERRORED: %s", conditionMessage(m4))
} else { record("A4", m4); FITS$A4 <- m4; SH$A4 <- grab(m4, "A4", "delta_D_S") }

# ---- tab:hier_events -------------------------------------------------------
SHD <- do.call(rbind, Filter(Negate(is.null), SH))
if (!is.null(SHD)) {
  # which window does each term belong to?
  SHD$event <- NA_character_
  for (e in EF$id) SHD$event[grepl(e, SHD$term, fixed = TRUE)] <- e
  SHD$placebo <- EF$placebo[match(SHD$event, EF$id)]
  SHD$anchor  <- EF$anchor[match(SHD$event, EF$id)]
  SHD$label   <- EF$label[match(SHD$event, EF$id)]
  # the 18 stablecoin coefficients the joint band will cover
  SHD$in_joint_18 <- (SHD$fit == "A3" | SHD$fit == "A4" |
                      (SHD$fit == "A2" & grepl("Stablecoin", SHD$term)))
  write.csv(SHD, file.path(OUT, "hier_event_shifts.csv"), row.names = FALSE)
  add(""); add("=== tab:hier_events (point estimates; sup-t bands come from task B) ===")
  add("  %-4s %-22s %-10s %9s %8s   %-22s", "ev", "window", "shift", "estimate", "SE", "Wald 95%")
  for (i in order(SHD$fit, SHD$event)) {
    if (!isTRUE(SHD$in_joint_18[i])) next
    add("  %-4s %-22s %-10s %+9.4f %8.4f   [%+8.4f,%+8.4f]%s",
        SHD$event[i], substr(SHD$label[i], 1, 22), SHD$shift[i],
        SHD$estimate[i], SHD$se[i], SHD$wald_lo[i], SHD$wald_hi[i],
        if (isTRUE(SHD$placebo[i])) "  [PLACEBO]" else
        if (isTRUE(SHD$anchor[i])) "  [anchor]" else "")
  }
  n18 <- sum(SHD$in_joint_18, na.rm = TRUE)
  add("")
  add("  %d coefficients marked for the joint stablecoin band (spec expects 18)", n18)
  if (n18 != 18L)
    flag("%d stablecoin event coefficients marked, expected 18 (3 shifts x 6 windows)", n18)
  add("  sup-t columns are EMPTY here by design: the joint band over these")
  add("  coefficients is a bootstrap quantity and is filled by task B.")
  pl <- SHD[isTRUE(SHD$in_joint_18) & SHD$placebo %in% TRUE, , drop = FALSE]
  add("")
  add("  E4 is the PRE-REGISTERED PLACEBO. A shift there is a finding about the")
  add("  design, not about the Merge -- read it before reading the others.")
  add("  E2 is a ONE-WEEK anchor: a wide interval there is expected.")
}
saveRDS(list(fits = FITS, bases = BS, eps = EPS, events = EF),
        file.path(OUT, "hier_event_fits.rds"))

add("")
if (length(viol)) {
  add("=== %d VIOLATION(S) -- reported, not suppressed ===", length(viol))
  for (v in viol) add("  * %s", v)
} else add("=== no violations ===")
add("")
add("Say 'activity around the event', never 'the effect of the event'.")
add("Labels map to inflow / outflow at the emission layer; identifiers unchanged.")
writeLines(L, file.path(OUT, "hier_events_report.txt"))
cat("\nwrote hier_event_shifts.csv, hier_event_fits.rds, hier_events_report.txt to", OUT, "\n")
