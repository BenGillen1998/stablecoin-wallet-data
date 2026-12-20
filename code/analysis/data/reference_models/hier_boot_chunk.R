#!/usr/bin/env Rscript
# ============================================================
# hier_boot_chunk.R -- TASK B, ARRAY PHASE. One chunk of bootstrap replicates:
# simulate along the tree, refit A1-A4, recompute every emitted quantity, save.
#
#   Rscript hier_boot_chunk.R
#   Env: HIER_PANEL, HIER_FITS, BOOT_OUT, BOOT_B [500], N_WEEKS [260],
#        SLURM_ARRAY_TASK_ID / SLURM_ARRAY_TASK_COUNT, BOOT_SEED [20260908],
#        BOOT_MODE [parametric | case]
#
# BOOT_MODE=case (2026-09-15) replaces the simulated panel with a WALLET
# resample of the real one -- resample_wallets() in hier_boot_lib.R says why.
# The refits and every quantity after them are the same code in both modes.
#
# ---------------------------------------------------------------------------
# RESUMABLE AND SEED-STABLE. Replicate r is seeded from BOOT_SEED + r, so a
# replicate always produces the same panel regardless of which task computes it
# or how many tasks the array has. A finished rep_*.rds is skipped, so a
# resubmitted array picks up where it stopped -- and the merge counts task ids,
# not files, so a partial chunk cannot look complete.
#
# n_ok, NOT B. A replicate can fail three ways and each is recorded rather than
# quietly dropped: the simulated panel can be internally inconsistent (checked
# before any refit), a refit can error, or a refit can converge to something the
# house bar rejects. The merge reports how many of each.
#
# THE BASES ARE THE FITTED ONES, reused unchanged on every replicate. They come
# out of hier_fits.rds rather than being rebuilt from the simulated panel: a
# replicate whose activity pattern differs would otherwise get its own knots and
# its curves would not be comparable to the fit's.
# ============================================================

suppressMessages({ library(glmmTMB); library(splines) })
`%||%` <- function(a, b) {
  if (is.null(a)) return(b)
  if (is.character(a) && length(a) == 1L && (is.na(a) || !nzchar(a))) return(b)
  a
}
for (f in c("hier_lib.R", "hier_fit_lib.R", "hier_boot_lib.R"))
  if (!file.exists(f)) stop("missing ", f, " beside this script")
source("hier_lib.R"); source("hier_fit_lib.R"); source("hier_boot_lib.R")

PANEL <- Sys.getenv("HIER_PANEL") %||% "hier_panel.rds"
FITSF <- Sys.getenv("HIER_FITS")  %||% "hier_fits.rds"
OUTB  <- Sys.getenv("BOOT_OUT")   %||% "bootstrap"
B     <- as.integer(Sys.getenv("BOOT_B") %||% "500")
NW    <- as.integer(Sys.getenv("N_WEEKS") %||% "260")
SEED  <- as.integer(Sys.getenv("BOOT_SEED") %||% "20260908")
TID   <- as.integer(Sys.getenv("SLURM_ARRAY_TASK_ID") %||% "1")
TCT   <- as.integer(Sys.getenv("SLURM_ARRAY_TASK_COUNT") %||% "1")
MODE  <- Sys.getenv("BOOT_MODE") %||% "parametric"
if (!MODE %in% c("parametric", "case"))
  stop("BOOT_MODE must be 'parametric' or 'case', not '", MODE, "'")

# ---- BOOT_EVENTS (decision 1, 2026-09-16) ----------------------------------
# With BOOT_EVENTS=1 the replicate also refits the four EVENT specifications and
# keeps their fixed effects, which is what the joint band over the 18 stablecoin
# event coefficients is built from. It roughly doubles the per-replicate cost
# (about 10 min of main fits, about 11 of event fits on PRIMARY_bal), so it is a
# flag rather than unconditional. The windows are FROZEN: event_windows.R is the
# single source of truth and is sourced, never re-derived here.
EVENTS <- identical(Sys.getenv("BOOT_EVENTS"), "1")
EF <- NULL
if (EVENTS) {
  EWF <- Sys.getenv("EVENT_WINDOWS") %||% "event_windows.R"
  if (!file.exists(EWF))
    stop("BOOT_EVENTS=1 but ", EWF, " is not beside this script -- the event windows are",
         " pre-registered and are never re-derived, so this must not fall back to a guess")
  # SAME frozen md5 hier_events.R pins. The merge's term-name gate catches a
  # changed SPECIFICATION but not changed WINDOW BOUNDARIES -- E1..E6 keep their
  # names whatever weeks they cover -- so the windows file is pinned here too.
  # A test may point at its own windows via EVENT_WINDOWS + EVENT_WINDOWS_MD5,
  # and that run is stamped into the marker so its replicates can never be
  # merged as if they were on the pre-registered windows.
  EW_MD5_FROZEN <- "10e2eed86a7d1710899f621ed3eb3b3c"
  EW_GOT <- unname(tools::md5sum(EWF))
  EW_EXPECT <- Sys.getenv("EVENT_WINDOWS_MD5") %||% EW_MD5_FROZEN
  if (!identical(EW_GOT, EW_EXPECT))
    stop(sprintf("%s has md5 %s but %s was expected -- the event windows are pre-registered",
                 EWF, EW_GOT, EW_EXPECT))
  TESTW <- !identical(EW_EXPECT, EW_MD5_FROZEN)
  if (TESTW) cat(sprintf("** TEST WINDOWS: %s md5 %s, NOT the frozen file\n", EWF, EW_GOT))
  source(EWF)
  if (!exists("EVENTS_FORMAL")) stop(EWF, " did not define EVENTS_FORMAL")
  EF <- EVENTS_FORMAL
  if (!all(c("id", "t_lo", "t_hi") %in% names(EF)))
    stop("EVENTS_FORMAL needs id, t_lo and t_hi")
  if (nrow(EF) != 6L) stop("expected the 6 frozen formal windows, found ", nrow(EF))
} else TESTW <- FALSE

# ---- BOOT_CENTRE (2026-10-05; Ben: rerun every replicate) --------------------
# frame (the default, every ensemble before this date): asset_long() centres log A on each
# replicate's OWN frame mean, so log_amount_c = 0 is a different amount in every replicate and the
# A3/A4 curves (drawn at log_amount_c = 0) differ by more than sampling. full: the constants are
# fixed at the FULL panel's, exactly where the main fits centre, and every replicate's fits, its
# headline and its curves use them. Slopes, contrasts and the headline averages are unchanged by
# the switch (a shift in a regressor moves only the intercept); the A3/A4 curves are not. Stamped
# into the marker, so a centre=full run can never resume into, or be merged with, a frame-centred
# reps/ directory, and into every replicate file, so the merge-side check can read it back.
CENTRE_MODE <- Sys.getenv("BOOT_CENTRE") %||% "frame"
if (!CENTRE_MODE %in% c("frame", "full"))
  stop("BOOT_CENTRE must be 'frame' or 'full', not '", CENTRE_MODE, "'")

REPS  <- file.path(OUTB, "reps"); dir.create(REPS, recursive = TRUE, showWarnings = FALSE)

# ONE reps/ DIRECTORY, ONE BOOTSTRAP. The merge reads every rep_*.rds it finds and
# a finished replicate id is skipped here, so a wallet-bootstrap run pointed at
# the parametric reps/ would leave the parametric files standing and the merge
# would turn two ensembles into one set of bands. The marker records mode and
# seed; a run that disagrees stops before its first replicate. Replicates written
# before the marker existed are parametric, and only a parametric run resumes them.
# The marker carries BOOT_EVENTS too: an events=1 replicate holds fields an
# events=0 one does not, and merging the two would give the event bands a
# smaller ensemble than the report's n_ok without saying so. A run whose flag
# disagrees with the directory therefore stops here, before its first replicate.
MARK <- file.path(OUTB, ".boot_mode")
WANT <- sprintf("mode=%s|seed=%d%s%s%s%s", MODE, SEED,
                if (MODE == "case") "|unit=wallet|strata=role" else "",
                if (EVENTS) "|events=1" else "",
                if (EVENTS && TESTW) "|testwindows=1" else "",
                if (CENTRE_MODE == "full") "|centre=full" else "")
if (file.exists(MARK)) {
  got <- readLines(MARK, n = 1L, warn = FALSE)
  if (!identical(got, WANT))
    stop(sprintf("%s says '%s' but this run is '%s' -- point BOOT_OUT at a fresh directory",
                 MARK, got, WANT))
} else if (length(list.files(REPS, "^rep_[0-9]+[.]rds$"))) {
  if (MODE != "parametric")
    stop(REPS, " holds replicates written before .boot_mode existed; they are parametric",
         " -- point BOOT_OUT at a fresh directory")
} else {
  # temp + rename: array tasks start together, and a task reading the marker must
  # see all of it or none of it
  tmpm <- sprintf("%s.%s.tmp", MARK, Sys.getenv("SLURM_ARRAY_TASK_ID", as.character(Sys.getpid())))
  writeLines(WANT, tmpm); file.rename(tmpm, MARK)
}

H  <- readRDS(PANEL)
FF <- readRDS(FITSF)
BS <- FF$bases; EPS <- FF$eps %||% 1e-6; fits <- FF$fits
cat(sprintf("task %d of %d | B = %d | panel %d cells | eps %.3g | %s\n",
            TID, TCT, B, nrow(H), EPS, WANT))
if (length(fits) < 4L) stop("need all four fits A1-A4 in ", FITSF)

# the fitted blocks are only simulated FROM in parametric mode
PR <- if (MODE == "parametric") boot_prep(fits, H, BS, EPS) else NULL
KEYS <- c("wallet_episode", "t_num", "tenure", "ETHPRICE_z", "T6MFF_z", "role")
CEN <- NULL
if (CENTRE_MODE == "full") {
  CEN <- lapply(c(throughput = "throughput", magnitude = "magnitude", direction = "direction"),
                function(w) frame_centres(H, H[, KEYS, drop = FALSE], w, EPS))
  cat(sprintf("log A centring FIXED at the full panel's: A3 (magnitude) Stablecoin %.6f | A4 (direction) Stablecoin %.6f\n",
              CEN$magnitude[["Stablecoin"]], CEN$direction[["Stablecoin"]]))
}

# the reference grid -- IDENTICAL to hier_emit.R's, so replicate curves and the
# point curves are the same object evaluated at the same places
ref_lvl <- levels(H$role)[1]
GRID <- attach_bases(data.frame(
  t_num = seq_len(NW), tenure = median(H$tenure, na.rm = TRUE),
  ETHPRICE_z = 0, T6MFF_z = 0,
  role = factor(ref_lvl, levels = levels(H$role)),
  wallet_episode = factor(levels(H$wallet_episode)[1], levels = levels(H$wallet_episode)),
  log_amount_c = 0, stringsAsFactors = FALSE), BS)

mine <- seq(TID, B, by = TCT)
cat(sprintf("this task owns %d replicate(s): %s%s\n", length(mine),
            paste(utils::head(mine, 6), collapse = ","),
            if (length(mine) > 6) ", ..." else ""))

for (r in mine) {
  f <- file.path(REPS, sprintf("rep_%04d.rds", r))
  if (file.exists(f)) { cat(sprintf("  rep %4d already on disk, skipping\n", r)); next }
  t0 <- Sys.time()
  set.seed(SEED + r)          # seed by REPLICATE, not by task
  res <- tryCatch({
    S <- if (MODE == "case") resample_wallets(H) else simulate_tree(PR, H)
    bad <- check_replicate(S, EPS)
    if (length(bad)) {
      list(ok = FALSE, reason = paste("inconsistent replicate:", paste(bad, collapse = "; ")))
    } else {
      PLs <- attach_bases(participation_long(S, S[, KEYS, drop = FALSE]), BS)
      THs <- attach_bases(asset_long(S, S[, KEYS, drop = FALSE], "throughput", EPS,
                                     centre = CEN[["throughput"]]), BS)
      THs$amount_millions <- THs$value / 1e6
      MGs <- attach_bases(asset_long(S, S[, KEYS, drop = FALSE], "magnitude", EPS,
                                     centre = CEN[["magnitude"]]), BS)
      MGs <- MGs[MGs$asset == "Stablecoin", , drop = FALSE]
      DRs <- attach_bases(asset_long(S, S[, KEYS, drop = FALSE], "direction", EPS,
                                     centre = CEN[["direction"]]), BS)
      DRs <- DRs[DRs$asset == "Stablecoin", , drop = FALSE]
      DRs$M_S <- S$M_S[match(paste(DRs$wallet_episode, DRs$t_num),
                             paste(S$wallet_episode, S$t_num))]
      ctrl <- glmmTMBControl(optCtrl = list(iter.max = 10000, eval.max = 10000))
      m1 <- fit_in_frame(paste("y ~ 0 + stage + stage:CAL + stage:ETHPRICE_z +",
              "stage:T6MFF_z + stage:role + us(0 + stage | wallet_episode)"),
              PLs, BS, family = binomial(), control = ctrl)
      m2 <- fit_in_frame(paste("amount_millions ~ 0 + asset + asset:CAL + asset:TEN +",
              "asset:ETHPRICE_z + asset:T6MFF_z + asset:role +",
              "us(0 + asset | wallet_episode)"),
              THs, BS, disp_rhs = "~ 0 + asset", family = Gamma(link = "log"), control = ctrl)
      m3 <- fit_in_frame(paste("value ~ CAL + TEN + ETHPRICE_z + T6MFF_z +",
              "log_amount_c + role + (1 | wallet_episode)"),
              MGs, BS, family = ordbeta(link = "logit"), control = ctrl)
      m4 <- fit_in_frame(paste("value ~ CAL + TEN + ETHPRICE_z + T6MFF_z +",
              "log_amount_c + M_S + role + (1 | wallet_episode)"),
              DRs, BS, family = binomial(), control = ctrl)
      fr <- list(A1 = m1, A2 = m2, A3 = m3, A4 = m4)
      hv <- lapply(names(fr), function(k) fit_verdict(fit_health(fr[[k]], k)))
      names(hv) <- names(fr)
      if (!all(vapply(hv, function(x) x$ok, TRUE))) {
        list(ok = FALSE, reason = paste("refit did not converge:",
             paste(sprintf("%s(%s)", names(hv), vapply(hv, function(x) x$msg, "")) [
               !vapply(hv, function(x) x$ok, TRUE)], collapse = "; ")))
      } else {
        q <- boot_quantities(fr, S, GRID, BS, EPS, NW, centre = CEN)
        # every fit's whole fixed-effect vector. The role contrasts ARE fixed
        # effects (A3/A4 "roleX", A1/A2 "stageX:roleY" / "assetX:roleY"), so
        # this is all the role-contrast bands need and it costs no extra fitting.
        cf <- lapply(fr, boot_fixef)

        ev <- NULL; evok <- NULL
        if (EVENTS) {
          # EV is attached ONLY HERE, after the main fits and their quantities
          # have been computed, so nothing above this line can see it and the
          # main fits stay bit-identical to an events=0 run at the same seed.
          # That is what lets this ensemble reproduce the 12080919 bands exactly.
          PLs$EV <- boot_ev_matrix(PLs$t_num, EF)
          THs$EV <- boot_ev_matrix(THs$t_num, EF)
          MGs$EV <- boot_ev_matrix(MGs$t_num, EF)
          DRs$EV <- boot_ev_matrix(DRs$t_num, EF)
          edat <- list(A1 = PLs, A2 = THs, A3 = MGs, A4 = DRs)
          edsp <- list(A1 = NULL, A2 = "~ 0 + asset", A3 = NULL, A4 = NULL)
          efam <- list(A1 = binomial(), A2 = Gamma(link = "log"),
                       A3 = ordbeta(link = "logit"), A4 = binomial())
          ev <- list(); evok <- list()
          for (k in c("A1", "A2", "A3", "A4")) {
            me <- tryCatch(suppressWarnings(fit_in_frame(
                     BOOT_EVENT_RHS[[k]], edat[[k]], BS,
                     disp_rhs = edsp[[k]], family = efam[[k]], control = ctrl)),
                   error = function(e) e)
            # An event fit that fails does NOT fail the replicate. The main fits
            # carry the headline, the curves and the role contrasts, and throwing
            # those away because an ancillary event refit missed the convergence
            # bar would shrink every band for no reason. The merge counts the
            # event ensemble separately and reports both n_ok values.
            if (inherits(me, "error")) { evok[[k]] <- FALSE; next }
            evok[[k]] <- isTRUE(fit_verdict(fit_health(me, k))$ok)
            ev[[k]] <- boot_fixef(me)
          }
        }
        list(ok = TRUE, curves = q$curves, headline = q$headline,
             spreads = q$spreads, coefs = cf, event_coefs = ev, event_ok = evok,
             mins = as.numeric(difftime(Sys.time(), t0, units = "mins")))
      }
    }
  }, error = function(e) list(ok = FALSE, reason = sprintf("error: %s", conditionMessage(e))))
  res$mode <- MODE; res$seed <- SEED + r
  if (!is.null(CEN)) res$centre <- CEN
  tmp <- paste0(f, ".tmp"); saveRDS(res, tmp); file.rename(tmp, f)
  # the event fits are reported per replicate: a run where one of them quietly
  # failed everywhere would otherwise look like a clean ensemble until the merge
  evtxt <- ""
  if (EVENTS && isTRUE(res$ok)) {
    bad <- names(res$event_ok)[!vapply(res$event_ok, isTRUE, TRUE)]
    evtxt <- if (length(bad)) sprintf(" | events FAILED: %s", paste(bad, collapse = ",")) else " | events ok"
  }
  cat(sprintf("  rep %4d %s%s (%.1f min)\n", r, if (isTRUE(res$ok)) "ok" else paste("FAILED --", res$reason),
              evtxt, as.numeric(difftime(Sys.time(), t0, units = "mins"))))
}
cat("chunk done.\n")
