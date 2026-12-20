# ============================================================
# now_lib.R -- shared helpers for the [NOW]-runnable advisor-memo KPIs.
# SOURCED, not run; writes nothing.
#
# Ground rules implemented here (memo section 6.1):
#   * ONE frozen extract: every script reads the published panel snapshot
#     joint_freq_simple_results/joint_model_data.rds and records its md5,
#     so each output CSV is versioned against the exact panel it came from.
#   * ONE week definition: the panel's own Monday-UTC weeks
#     (2020-01-06 .. 2024-12-23, t_num 1..260, origin 2019-12-30).
#     load_panel() ASSERTS this rather than trusting it.
#   * Named denominator populations, fixed here as constants so every
#     script labels its outputs with the same vocabulary:
#       "wallet-weeks"        all cells inside episodes (tab:streams basis)
#       "active weeks"        wallet-weeks with any of the 4 streams > 0
#       "stream-active weeks" wallet-weeks with THAT stream > 0
#   * SCOPE CAVEAT: the published panel's stablecoin streams are USDT plus
#     a trace of GUSD (tokenfix README: USDC/DAI/BUSD/TUSD/FRAX were
#     silently dropped by the legacy generator). Every SC-involving output
#     carries SC_SCOPE_NOTE and is participation/counts only -- no USD
#     amounts before the renormalized panel lands.
# ============================================================

suppressMessages({ library(dplyr); library(tidyr) })

`%||%` <- function(a, b) if (is.null(a) || !nzchar(a)) b else a
stamp <- function(msg) cat(sprintf("[%s] %s\n", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), msg))

# ---- frozen inputs ----------------------------------------------------------
PANEL_RDS <- Sys.getenv("PANEL_RDS") %||%
  "../joint_freq_simple_results/joint_model_data.rds"
CAL_CSV_M0 <- Sys.getenv("CAL_CSV_M0") %||%
  "../joint_freq_simple_results/simple_joint_simul_ci_calendar.csv"
ROLES_CSV <- Sys.getenv("ROLES_CSV") %||% "../wallet_roles/wallet_roles.csv"
OUT_DIR <- Sys.getenv("NOW_OUT") %||% "out"
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)

# ---- panel profile ----------------------------------------------------------
# PANEL_PROFILE selects which panel's expectations apply. Default "published"
# reproduces the original behaviour EXACTLY, so existing runs are unaffected.
#
# Why a profile at all: the corrected (tokenfix) panel has different episode
# and wallet-week counts (1,142 / 120,558 vs 1,144 / 120,237 -- two episodes
# merged when the recovered tokens filled gaps), so load_panel()'s asserts
# fired before the reconciliation gate was ever reached. The suite could not
# load the corrected panel at all.
#
# The split that matters: the STRUCTURAL conventions (Monday bins, the exact
# 2020-01-06..2024-12-23 window, t_num 1..260, four response levels, the
# episode and wallet-week counts) are what the gate actually protects, and
# they are checkable on any panel. The ZERO RATES are not -- on a new panel
# they are an OUTPUT, not a target. So on a profile with no published rates
# the gate reports them instead of asserting them, and checks them for
# stability against its own previous run.
PANEL_PROFILE <- Sys.getenv("PANEL_PROFILE") %||% "published"

PANEL_PROFILES <- list(
  published = list(
    n_episodes = 1144L, n_wallet_weeks = 120237L,
    zero_rates = c(eth_bought = 0.136, eth_sold = 0.205,
                   sc_bought = 0.717, sc_sold = 0.732),
    both_sc_zero = 0.711, all4_zero = 0.086,
    sc_scope = paste(
      "SCOPE: published panel; stablecoin streams are USDT + a trace of GUSD",
      "(legacy generator dropped USDC/DAI/BUSD/TUSD/FRAX). Participation/counts",
      "only. Rerun against the renormalized (tokenfix) panel when it lands.")),
  tokenfix = list(
    # 482,232 rows / 4 responses = 120,558 wallet-weeks; 1,142 episodes.
    n_episodes = 1142L, n_wallet_weeks = 120558L,
    # No published targets: tab:streams has not been restated for this panel.
    # These are what the run REPORTS, for the table to be updated FROM.
    zero_rates = NULL, both_sc_zero = NULL, all4_zero = NULL,
    sc_scope = paste(
      "SCOPE: corrected (tokenfix) panel; stablecoin streams are the 19-contract",
      "USD-pegged set read via raw_value / canonical decimals (tokenfix's table",
      "holds 20 entries: these 19 plus WETH, which feeds the ETH streams and is",
      "not USD-pegged). SC amounts are on the corrected scale, so SC-side numbers",
      "here SUPERSEDE the published ones and are NOT comparable to outputs",
      "stamped with the published scope.")),
  # The ADOPTED primary (queue item B2). Structurally identical to tokenfix --
  # exclusion_rebuild.R inherits episode structure and scaled covariates
  # unchanged and moves only y -- so the same hard asserts apply and any
  # difference in these counts means the panel is not the wrap arm.
  tokenfix_wrap = list(
    n_episodes = 1142L, n_wallet_weeks = 120558L,
    zero_rates = NULL, both_sc_zero = NULL, all4_zero = NULL,
    sc_scope = paste(
      "SCOPE: corrected (tokenfix) panel with the WETH-WRAP EXCLUSION adopted as",
      "primary (rule D4 fired at 7.76%/7.60% of the ETH streams against a 1%",
      "threshold). The arm removes 0.00% of BOTH stablecoin streams and drives",
      "only 18 cells from positive to zero, so STABLECOIN-side numbers must be",
      "IDENTICAL to the including build -- any material SC difference is a join",
      "error, not a result. ETH-side volumes drop by ~6.8%/6.7%.")),
  # The no-delegatecall rebuild. Episode structure and the wallet-week grid are
  # INHERITED -- a trace-leg filter changes recorded volume, not the at-risk
  # window -- so the same hard asserts apply and any difference in these counts
  # means the rebuild did something it was not supposed to. If they fire, read
  # token_fix/nodc_identity_gate.R's episode accounting before changing them:
  # a moved episode count is the finding, not a number to update here.
  tokenfix_nodc = list(
    n_episodes = 1142L, n_wallet_weeks = 120558L,
    zero_rates = NULL, both_sc_zero = NULL, all4_zero = NULL,
    sc_scope = paste(
      "SCOPE: corrected (tokenfix) panel with DELEGATECALL FRAMES EXCLUDED from",
      "the Ether trace legs. A delegatecall frame carries the caller's value",
      "without moving it; unfiltered they contributed 12.57% of eth_bought and",
      "16.81% of eth_sold wei. The filter reaches the TRACE path only --",
      "stablecoin amounts come from ERC-20 Transfer logs, which have no",
      "delegatecall analogue -- so STABLECOIN numbers must be IDENTICAL to the",
      "including build and any difference is a join error. Ether positives fall",
      "as entirely-delegatecall cells become structural zeros.")),
  # The EXCLUSION fallback: keep the frames, drop the affected addresses. The
  # roster changes by design, so the episode and wallet-week counts are NULL --
  # they are results of the arm, not targets it must hit. Note what this costs:
  # a changed roster moves the ns() knots, which sit at quantiles of the fitted
  # data, so zeta / kappa / Sigma stay comparable to the primary but the
  # CALENDAR AND TENURE CURVES DO NOT. That asymmetry is the B3 rerank lesson
  # and it is an argument for the rebuild over this arm, not a detail.
  tokenfix_exclusion = list(
    n_episodes = NULL, n_wallet_weeks = NULL,
    zero_rates = NULL, both_sc_zero = NULL, all4_zero = NULL,
    sc_scope = paste(
      "SCOPE: corrected (tokenfix) panel with the delegatecall-AFFECTED ADDRESSES",
      "REMOVED FROM THE ROSTER, as the comparison fallback to the no-delegatecall",
      "rebuild. Recorded volumes are untouched; the population narrows. Stablecoin",
      "quantities are NOT expected to be identical to the full-roster build --",
      "dropping an address removes its stablecoin activity too -- so the identity",
      "gate does NOT apply to this arm. Compare it to the rebuild on the headline",
      "covariances and the netting median, not cell by cell.")),
  # The JOURNAL PAPER'S PRIMARY as of 2026-09-08 (task P). Corrected roster:
  # ranked on value-bearing NON-delegatecall trace incidence with wraps KEPT in
  # the ranking, refilled to 1,000 real addresses, Ether streams built from the
  # delegatecall-filtered chunks, WETH-wrap legs subtracted, and episodes recut
  # by the 28-week rule AFTER that subtraction.
  #
  # COUNTS ARE NULL BY DESIGN and must stay that way. This arm changes the
  # roster (856 retained / 143 out / 144 in) AND the episode cut, so episodes
  # and wallet-weeks are OUTPUTS. Pinning them here would turn the first run's
  # numbers into a target that every later run has to reproduce, which is
  # backwards: it is the panel that defines them.
  #
  # SELECTION AND MEASUREMENT USE DIFFERENT RULES HERE, deliberately, and it is
  # the thing most likely to be mis-stated. Wraps count as real activity for
  # RANKING; wrap legs are removed from the STREAMS. A heavy wrapper can earn
  # its slot on wrapping and then have that volume subtracted from what is
  # measured. Do not describe the roster as "wrap-excluded".
  rerank_nodcvol = list(
    n_episodes = NULL, n_wallet_weeks = NULL,
    zero_rates = NULL, both_sc_zero = NULL, all4_zero = NULL,
    new_roster = TRUE,
    sc_scope = paste(
      "SCOPE: corrected-roster (rerank_nodcvol) panel -- the journal paper's",
      "primary, replacing exclusion_wrap. Stablecoin streams are the same",
      "19-contract set on the corrected scale and are reached by NEITHER",
      "correction: the delegatecall filter is a trace-leg predicate and ERC-20",
      "Transfer logs have no delegatecall analogue, and the wrap subtraction",
      "removes WETH-counterparty legs, which are not USD-pegged. So for the 856",
      "retained addresses every stablecoin cell must be BIT-IDENTICAL to",
      "exclusion_wrap's on an ADDRESS x WEEK join -- never an episode-id join,",
      "since episodes renumber. That is task P4's gate. Ether numbers DO move,",
      "on both counts, and the accounting is task P5's.")),
  # THE FINAL ROSTER (2026-09-16). The $1 per-leg floor applies to the RANKING as
  # well as the streams (the P1 final roster); wrap legs are removed from the
  # streams before the episode cut and delegatecall frames are excluded. The panel
  # is fourcell_PRIMARY/joint_model_data.rds (md5 b54eb632): 1,000 addresses,
  # 1,162 episodes, 123,446 wallet-weeks. It is a DIFFERENT roster from every
  # profile above, so counts are reported, never asserted. Its stablecoin cells
  # are not bit-identical to any earlier build either -- the floor drops
  # sub-dollar legs -- so stablecoin identity is task P4's check on the UNFLOORED
  # cells (job 12101331: 490 addresses shared with exclusion_wrap_refix, 72,325
  # cells, 0 over tolerance). rerank_nodcvol's scope note describes the earlier
  # corrected roster (856 retained addresses, bit-identical cells) and would be
  # wrong stamped on this panel's outputs, which is why this profile exists.
  final_roster = list(
    n_episodes = NULL, n_wallet_weeks = NULL,
    zero_rates = NULL, both_sc_zero = NULL, all4_zero = NULL,
    new_roster = TRUE,
    sc_scope = paste(
      "SCOPE: final-roster panel (fourcell_PRIMARY, md5 b54eb632) -- the journal",
      "paper's primary: 1,000 addresses, 1,162 episodes, 123,446 wallet-weeks.",
      "The $1 per-leg floor applies to the ranking and to the streams; wrap legs",
      "are removed from the streams and delegatecall frames are excluded.",
      "Stablecoin streams are the 19-contract set. Because the floor drops",
      "sub-dollar legs they are not bit-identical to earlier builds; stablecoin",
      "identity is checked on the unfloored cells by task P4 (490 addresses shared",
      "with exclusion_wrap_refix, 72,325 cells, 0 over tolerance).")),
  # note B (2026-10-06): the same panel rebuilt on the DEDUPLICATED ERC-20 extract. Same roster, episodes
  # and wallet-weeks (gated by panel_dedup_gate.R); every stablecoin and WETH leg counted once.
  # 2026-10-06 (Ben: deduplicate the traces too and re-rank): a NEW roster -- the deduplicated ranking's top
  # 1,000 -- built from trace legs AND stablecoin/WETH transfers each counted once. Counts are reported, never
  # asserted (a new roster), as for final_roster.
  final_roster_dd = list(
    n_episodes = NULL, n_wallet_weeks = NULL,
    zero_rates = NULL, both_sc_zero = NULL, all4_zero = NULL,
    new_roster = TRUE,
    sc_scope = paste(
      "SCOPE: the final-roster panel REBUILT ON THE DEDUPLICATED TRACES AND ERC-20 EXTRACT (fourcell_PRIMARY_dd,",
      "2026-10-06): the top 1,000 of P1's ranking recounted on the deduplicated traces (roster_dedup/",
      "p1_roster_dedup.rds, certified exact); every trace leg, stablecoin and WETH transfer counted once",
      "(eth/trace_dedup_scoped, eth/erc20_dedup); $1 per-leg floor, wrap legs removed, delegatecall frames",
      "excluded, 19-contract stablecoin set, as before.")),
  final_roster_dedup = list(
    n_episodes = 1162L, n_wallet_weeks = 123446L,
    zero_rates = NULL, both_sc_zero = NULL, all4_zero = NULL,
    new_roster = TRUE,
    sc_scope = paste(
      "SCOPE: the final-roster panel REBUILT ON THE DEDUPLICATED ERC-20 EXTRACT (fourcell_PRIMARY_dedup,",
      "note B 2026-10-06): the same 1,000 addresses, 1,162 episodes and 123,446 wallet-weeks as",
      "fourcell_PRIMARY (md5 b54eb632); stablecoin and WETH-transfer legs read from eth/erc20_dedup (one",
      "row per transfer key), trace legs unchanged; $1 per-leg floor, wrap legs removed, delegatecall",
      "frames excluded, 19-contract stablecoin set, as before."))
)
if (!PANEL_PROFILE %in% names(PANEL_PROFILES))
  stop("PANEL_PROFILE must be one of: ", paste(names(PANEL_PROFILES), collapse = ", "))
PROF <- PANEL_PROFILES[[PANEL_PROFILE]]

PAPER_ZERO_RATES     <- PROF$zero_rates
PAPER_BOTH_SC_ZERO   <- PROF$both_sc_zero
PAPER_ALL4_ZERO      <- PROF$all4_zero
PAPER_N_WALLET_WEEKS <- PROF$n_wallet_weeks
PAPER_N_EPISODES     <- PROF$n_episodes
SC_SCOPE_NOTE        <- PROF$sc_scope
# TRUE for a profile whose ROSTER differs from the adopted one. Acceptance
# targets fixed on the adopted roster (M2's 367 qualifying addresses, ...) cannot
# hold on it by construction, so scripts report rather than assert there.
PROFILE_NEW_ROSTER   <- isTRUE(PROF$new_roster)

RESP_LEVELS <- c("eth_bought", "eth_sold", "sc_bought", "sc_sold")

base_wallet <- function(x) sub("_ep\\d+$", "", as.character(x))

# ---- panel loader with convention asserts -----------------------------------
# Returns the long panel plus a wide wallet-week table (one row per cell,
# activity indicators per stream) since every [NOW] KPI is participation-based.
load_panel <- function(path = PANEL_RDS) {
  if (!file.exists(path)) stop("panel snapshot not found: ", path)
  md <- readRDS(path)
  stopifnot(all(c("week", "wallet", "response", "y", "t_num") %in% names(md)))

  # one week definition everywhere (memo 6.1): Monday bins, exact window
  wk <- sort(unique(md$week))
  stopifnot(all(weekdays(wk) == weekdays(as.Date("2020-01-06"))))  # Mondays
  stopifnot(min(wk) == as.Date("2020-01-06"), max(wk) == as.Date("2024-12-23"))
  stopifnot(all(range(md$t_num) == c(1, 260)))
  stopifnot(identical(levels(md$response), RESP_LEVELS))
  # profile-dependent, and the likeliest user error is grabbing the wrong
  # joint_model_data.rds -- so say which panel this looks like, not just
  # "is not TRUE".
  # NULL counts mean "this profile changes the roster BY DESIGN, so the counts
  # are an OUTPUT, not a target" -- the same split already applied to zero
  # rates. The STRUCTURAL conventions above (Monday bins, the exact window,
  # t_num 1..260, four response levels) stay HARD for every profile, because
  # those are the real drift check and no legitimate arm moves them.
  if (is.null(PAPER_N_EPISODES)) {
    stamp(sprintf("profile '%s' does not fix an episode count -- REPORTING %d.",
                  PANEL_PROFILE, nlevels(md$wallet)))
  } else if (!identical(nlevels(md$wallet), PAPER_N_EPISODES))
    stop(sprintf(paste0(
      "episode count %d does not match PANEL_PROFILE='%s' (expects %d).\n",
      "  This panel is not the one the profile describes. Published = 1144,\n",
      "  corrected (tokenfix) = 1142. Either pass the other panel or set\n",
      "  PANEL_PROFILE to match the file you actually pulled."),
      nlevels(md$wallet), PANEL_PROFILE, PAPER_N_EPISODES))

  wide <- md %>%
    select(week, wallet, t_num, weeks_since_start, tx_count, response, y) %>%
    pivot_wider(names_from = response, values_from = y)
  if (is.null(PAPER_N_WALLET_WEEKS)) {
    stamp(sprintf("profile '%s' does not fix a wallet-week count -- REPORTING %d.",
                  PANEL_PROFILE, nrow(wide)))
  } else if (!identical(nrow(wide), PAPER_N_WALLET_WEEKS))
    stop(sprintf(paste0(
      "wallet-week count %d does not match PANEL_PROFILE='%s' (expects %d).\n",
      "  Published = 120237, corrected (tokenfix) = 120558."),
      nrow(wide), PANEL_PROFILE, PAPER_N_WALLET_WEEKS))

  wide <- wide %>%
    mutate(address = base_wallet(wallet),
           eth_b_act = eth_bought > 0, eth_s_act = eth_sold > 0,
           sc_b_act  = sc_bought  > 0, sc_s_act  = sc_sold  > 0,
           any_act   = eth_b_act | eth_s_act | sc_b_act | sc_s_act)

  list(long = md, ww = wide,
       md5 = tools::md5sum(path)[[1]],
       panel_path = normalizePath(path, winslash = "/"))
}

# ---- the hard reconciliation gate (memo 6.1 / M4 "be careful") --------------
# Zero rates recomputed from the snapshot must reproduce tab:streams at the
# paper's printed precision, and the two in-text shares must match. Any
# mismatch means the binning/episode conventions have drifted: STOP.
reconcile_or_stop <- function(p) {
  zr <- vapply(RESP_LEVELS, function(k)
    mean(p$long$y[p$long$response == k] == 0), numeric(1))
  both_sc_zero <- mean(!p$ww$sc_b_act & !p$ww$sc_s_act)
  all4_zero    <- mean(!p$ww$any_act)
  quantity <- c(paste0("zero_rate_", RESP_LEVELS),
                "share_no_SC_either_side", "share_all4_inactive")
  recomputed <- c(unname(zr), both_sc_zero, all4_zero)

  # --- profile WITH published targets: the original hard gate, unchanged ---
  if (!is.null(PAPER_ZERO_RATES)) {
    tab <- data.frame(quantity = quantity, recomputed = recomputed,
                      paper = c(unname(PAPER_ZERO_RATES), PAPER_BOTH_SC_ZERO, PAPER_ALL4_ZERO))
    tab$recomputed_rounded <- round(tab$recomputed, 3)
    tab$match <- tab$recomputed_rounded == tab$paper
    print(tab, row.names = FALSE, digits = 6)
    if (!all(tab$match))
      stop("HARD GATE FAILED: recomputed margins do not reproduce the paper ",
           "(tab:streams / sec 4). Fix binning or episode windows before ",
           "computing any KPI (memo 6.2 M4).")
    stamp("hard gate PASSED: tab:streams zero rates + in-text shares reproduced")
    return(invisible(tab))
  }

  # --- profile WITHOUT published targets (e.g. tokenfix) ---
  # The structural conventions were already asserted in load_panel(); those
  # are the drift check and they are HARD. What is left has no published
  # counterpart, so it is REPORTED for tab:streams to be restated from --
  # and pinned, so a later run that silently changes it is caught.
  tab <- data.frame(quantity = quantity, recomputed = recomputed,
                    paper = NA_real_, recomputed_rounded = round(recomputed, 3),
                    match = NA)
  print(tab[, c("quantity", "recomputed", "recomputed_rounded")],
        row.names = FALSE, digits = 6)
  stamp(sprintf("profile '%s' has no published margins -- REPORTING, not asserting.", PANEL_PROFILE))
  stamp("  (structural conventions were asserted in load_panel(); those are the drift gate.)")

  pin <- file.path(OUT_DIR, sprintf("panel_margins_%s.csv", PANEL_PROFILE))
  if (file.exists(pin)) {
    prev <- tryCatch(utils::read.csv(pin, comment.char = "#"), error = function(e) NULL)
    if (!is.null(prev) && all(c("quantity", "recomputed") %in% names(prev))) {
      d <- merge(tab[, c("quantity", "recomputed")], prev[, c("quantity", "recomputed")],
                 by = "quantity", suffixes = c("_now", "_prev"))
      drift <- max(abs(d$recomputed_now - d$recomputed_prev))
      if (is.finite(drift) && drift > 1e-9)
        stop(sprintf(paste0("PANEL DRIFT: margins changed by %.3g since %s.\n",
             "  The panel under PANEL_PROFILE='%s' is not the one these outputs were built from.\n",
             "  Delete that file deliberately if the panel was rebuilt on purpose."),
             drift, pin, PANEL_PROFILE))
      stamp(sprintf("margins reproduce the pinned %s exactly", basename(pin)))
    }
  } else {
    write.csv(tab[, c("quantity", "recomputed")], pin, row.names = FALSE)
    stamp(sprintf("pinned this panel's margins to %s (later runs are checked against it)", basename(pin)))
  }
  invisible(tab)
}

# ---- provenance stamp on every output ---------------------------------------
write_out <- function(df, file, script, p, notes = character()) {
  path <- file.path(OUT_DIR, file)
  con <- file(path, "w")
  writeLines(c(
    sprintf("# script: %s | run: %s", script, format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
    sprintf("# panel: %s", p$panel_path),
    sprintf("# panel md5: %s", p$md5),
    paste0("# ", strwrap(SC_SCOPE_NOTE, 100)),
    if (length(notes)) paste0("# ", unlist(strsplit(strwrap(notes, 100), "\n")))), con)
  write.csv(df, con, row.names = FALSE)
  close(con)
  stamp(sprintf("wrote %s (%d rows)", path, nrow(df)))
}
