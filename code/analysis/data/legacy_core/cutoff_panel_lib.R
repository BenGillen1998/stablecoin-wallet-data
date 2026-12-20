#!/usr/bin/env Rscript
# ============================================================
# cutoff_panel_lib.R -- panel construction + frozen-input helpers for
# cutoff_sensitivity.R. SOURCED, not run; writes nothing.
#
# build_panel() is gamma_01_data.R::build_model_data() kept step-for-step
# identical -- same 2020-01-01..2025-01-01 window, weekly aggregation,
# 28-consecutive-inactive-week episode split, episode completion, 1-week
# covariate lag, NA filter, t_num origin, per-episode tenure, long pivot --
# with exactly TWO parameterizations:
#   (1) the caller supplies the daily rows (so the wallet set / parquet
#       source can differ), and
#   (2) ETHPRICE/T6MFF are standardized with FROZEN constants (the primary
#       panel's), NOT re-centered on the new panel.
# Any other difference from gamma_01_data.R is a bug.
# ============================================================

suppressMessages({ library(lubridate); library(tidyr) })

# ---- weekly side info (verbatim from gamma_01_data.R) ----------------------
load_side_inf_weekly <- function(side_inf_all, week_start_day = 1) {
  side_inf_all %>%
    mutate(week = lubridate::floor_date(observation_date, "week",
                                        week_start = week_start_day)) %>%
    group_by(week) %>%
    summarise(ETHPRICE = dplyr::last(ETHPRICE[!is.na(ETHPRICE)]),
              T6MFF    = dplyr::last(T6MFF[!is.na(T6MFF)]), .groups = "drop")
}

# ---- daily rows from the parquet chunk dirs --------------------------------
# Reads only the columns the pipeline uses, from one or more chunk globs, and
# restricts to wallets_keep (lowercased address match).
load_daily <- function(patterns, wallets_keep) {
  suppressMessages({ library(DBI); library(duckdb) })
  con <- dbConnect(duckdb::duckdb(), dbdir = ":memory:")
  on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)
  cols <- "id, day, tx_count, wei_bought, wei_sold, wei_net, stable_bought, stable_sold, stable_net"
  aw <- dplyr::bind_rows(lapply(patterns, function(p)
    dbGetQuery(con, sprintf("SELECT %s FROM read_parquet('%s')", cols, p))))
  aw %>%
    mutate(wallet     = tolower(as.character(id)),
           date       = as.Date(day),
           eth_bought = as.numeric(wei_bought) / 1e18,
           eth_sold   = as.numeric(wei_sold)   / 1e18,
           tx_count   = as.integer(tx_count),
           sc_bought  = as.numeric(stable_bought),
           sc_sold    = as.numeric(stable_sold)) %>%
    filter(wallet %in% tolower(wallets_keep)) %>%
    select(wallet, date, eth_bought, eth_sold, sc_bought, sc_sold, tx_count)
}

# ---- the frozen pipeline ----------------------------------------------------
# transact_data:   wallet, date, eth_bought, eth_sold, sc_bought, sc_sold, tx_count
# side_inf_weekly: from load_side_inf_weekly()
# scale_freeze:    list(ETHPRICE=list(center,scale), T6MFF=list(center,scale))
# pre_episode_adjust: OPTIONAL. NULL (the default) leaves every existing caller
#   byte-identical -- this library builds the adopted panel and several arms, so
#   the hook must not perturb them. When supplied it is a function taking the
#   WIDE weekly frame (wallet, week, eth_bought, eth_sold, sc_bought, sc_sold,
#   tx_count) and returning the same shape with volumes adjusted.
#
#   IT RUNS BEFORE THE EPISODE CUT, AND THAT IS THE ENTIRE REASON IT EXISTS.
#   The wrap exclusion has always been applied downstream, in
#   exclusion_rebuild.R, which overwrites y on episode rows already labelled --
#   so episodes were cut on pre-exclusion activity. Subtracting here means the
#   28-week rule sees the streams that are actually modelled. Note `wallet` is
#   still the bare address at this point: episode ids (addr_epN) do not exist
#   until below, so an adjuster joins on address directly and must NOT strip a
#   suffix that is not there.
build_panel <- function(transact_data, side_inf_weekly, scale_freeze,
                        resp_lvls      = resp_levels,
                        week_start_day = 1,
                        start_date     = as.Date("2020-01-01"),  # FROZEN (gamma_01_data.R)
                        end_date       = as.Date("2025-01-01"),  # FROZEN (gamma_01_data.R)
                        churn_gap      = 28,                     # FROZEN (gamma_01_data.R)
                        pre_episode_adjust = NULL) {

  transact_data <- transact_data %>% filter(date >= start_date)

  start_full_week <- lubridate::ceiling_date(start_date, "week", week_start = week_start_day)
  end_full_week   <- lubridate::floor_date(end_date - lubridate::days(6), "week",
                                           week_start = week_start_day)

  weekly_transact <- transact_data %>%
    mutate(week = lubridate::floor_date(date, "week", week_start = week_start_day)) %>%
    group_by(wallet, week) %>%
    summarise(eth_bought = sum(eth_bought, na.rm = TRUE),
              eth_sold   = sum(eth_sold,   na.rm = TRUE),
              sc_bought  = sum(sc_bought,  na.rm = TRUE),
              sc_sold    = sum(sc_sold,    na.rm = TRUE),
              tx_count   = sum(tx_count,   na.rm = TRUE), .groups = "drop") %>%
    filter(week >= start_full_week, week <= end_full_week)

  # ---- the pre-episode hook, if one was supplied ---------------------------
  if (!is.null(pre_episode_adjust)) {
    if (!is.function(pre_episode_adjust)) stop("pre_episode_adjust must be a function")
    .before <- weekly_transact
    weekly_transact <- pre_episode_adjust(weekly_transact)
    # Shape is contractual: the episode cut, the completion fill and the pivot
    # all name these columns. An adjuster that drops or renames one produces a
    # panel that is wrong in a way no downstream gate is looking for.
    .need <- c("wallet", "week", "eth_bought", "eth_sold", "sc_bought", "sc_sold", "tx_count")
    .miss <- setdiff(.need, names(weekly_transact))
    if (length(.miss))
      stop("pre_episode_adjust dropped required column(s): ", paste(.miss, collapse = ", "))
    if (nrow(weekly_transact) != nrow(.before))
      stop(sprintf(paste0("pre_episode_adjust changed the row count (%d -> %d). It may ",
                          "only adjust VALUES: adding or dropping wallet-weeks here ",
                          "silently redefines the population before the episode cut."),
                   nrow(.before), nrow(weekly_transact)))
    .negs <- sum(weekly_transact$eth_bought < 0, weekly_transact$eth_sold < 0,
                 weekly_transact$sc_bought < 0, weekly_transact$sc_sold < 0)
    if (.negs) stop(sprintf("pre_episode_adjust left %d negative volume cell(s)", .negs))
  }

  # ACTIVITY PREDICATE, UNCHANGED. tx_count stays in it, because "the same
  # 28-week rule" is this rule applied to corrected streams, not a new rule.
  # It does mean a week whose entire volume was wrap keeps its slot on tx_count
  # alone; whether that matters is measured, not assumed -- episode_recut_report
  # below counts the weeks and episodes that would differ under a volume-only
  # predicate, so the choice is made against a number instead of in advance.
  active_weeks_only <- weekly_transact %>%
    filter(tx_count > 0 | eth_bought > 0 | eth_sold > 0 | sc_bought > 0 | sc_sold > 0) %>%
    arrange(wallet, week)

  if (!is.null(pre_episode_adjust)) {
    .vol_only <- weekly_transact %>%
      filter(eth_bought > 0 | eth_sold > 0 | sc_bought > 0 | sc_sold > 0) %>%
      arrange(wallet, week)
    .n_ep <- function(d) if (!nrow(d)) 0L else d %>% group_by(wallet) %>%
      mutate(.g = as.numeric(difftime(week, lag(week), units = "weeks")),
             .new = is.na(.g) | (.g - 1) >= churn_gap) %>%
      ungroup() %>% summarise(n = sum(.new)) %>% dplyr::pull(n)
    recut_report <- list(
      active_weeks_rule       = nrow(active_weeks_only),
      active_weeks_volumeonly = nrow(.vol_only),
      weeks_held_by_tx_count  = nrow(active_weeks_only) - nrow(.vol_only),
      episodes_rule           = .n_ep(active_weeks_only),
      episodes_volumeonly     = .n_ep(.vol_only))
  } else {
    recut_report <- NULL
  }

  episode_labels <- active_weeks_only %>%
    group_by(wallet) %>%
    mutate(weeks_since_prev = as.numeric(difftime(week, lag(week), units = "weeks")),
           new_episode = is.na(weeks_since_prev) | (weeks_since_prev - 1) >= churn_gap,
           episode_num = cumsum(new_episode)) %>%
    ungroup() %>%
    mutate(wallet_episode = as.factor(paste0(wallet, "_ep", episode_num))) %>%
    select(wallet, week, wallet_episode, episode_num)

  episode_bounds <- episode_labels %>%
    group_by(wallet_episode) %>%
    summarise(ep_start = min(week), ep_end = max(week), .groups = "drop")

  weekly_with_episodes <- weekly_transact %>%
    inner_join(episode_labels %>% select(wallet, week, wallet_episode),
               by = c("wallet", "week"))

  weekly_transact_completed <- weekly_with_episodes %>%
    left_join(episode_bounds, by = "wallet_episode") %>%
    group_by(wallet_episode) %>%
    complete(week = seq.Date(ep_start[1], ep_end[1], by = "week"),
             fill = list(eth_bought = 0, eth_sold = 0, sc_bought = 0,
                         sc_sold = 0, tx_count = 0)) %>%
    fill(wallet, ep_start, ep_end, .direction = "downup") %>%
    ungroup() %>% select(-ep_start, -ep_end) %>%
    mutate(wallet = as.factor(wallet_episode)) %>% select(-wallet_episode)

  full_data_weekly <- weekly_transact_completed %>%
    mutate(cov_week = week - lubridate::weeks(1)) %>%
    left_join(side_inf_weekly, by = c("cov_week" = "week")) %>%
    select(-cov_week)

  t0_week <- lubridate::floor_date(start_date, "week", week_start = week_start_day)
  model_data_wide <- full_data_weekly %>%
    filter(!is.na(ETHPRICE), !is.na(T6MFF)) %>%
    # FROZEN: the primary panel's centering/scaling constants. This line is
    # the ONLY substantive deviation from gamma_01_data.R, which re-centers
    # (scale()) on whatever panel it is given.
    mutate(ETHPRICE = (ETHPRICE - scale_freeze$ETHPRICE$center) / scale_freeze$ETHPRICE$scale,
           T6MFF    = (T6MFF    - scale_freeze$T6MFF$center)    / scale_freeze$T6MFF$scale,
           t_num    = as.numeric(difftime(week, t0_week, units = "weeks"))) %>%
    group_by(wallet) %>% mutate(weeks_since_start = t_num - min(t_num)) %>%
    ungroup() %>% droplevels()

  out <- model_data_wide %>%
    pivot_longer(cols = c(eth_bought, eth_sold, sc_bought, sc_sold),
                 names_to = "response", values_to = "y") %>%
    mutate(response = factor(response, levels = resp_lvls)) %>%
    droplevels()
  # Carried as an attribute rather than assigned into the global env: this
  # library is sourced by several arms and a hidden global would be read by
  # whichever one looked, including one that never set it.
  if (!is.null(recut_report)) attr(out, "recut_report") <- recut_report
  out
}

# ---- frozen-input recovery ---------------------------------------------------
# The primary snapshot stores the SCALED covariates. Recover the constants the
# primary build used (mean/sd over its wallet-week rows, scale() convention)
# from the raw side info, and verify they reproduce the stored values.
derive_scale_constants <- function(md, side_inf_weekly) {
  ww <- md %>%
    distinct(wallet, week, ETHPRICE, T6MFF) %>%
    mutate(cov_week = week - lubridate::weeks(1)) %>%
    left_join(side_inf_weekly %>% rename(ETHPRICE_raw = ETHPRICE, T6MFF_raw = T6MFF),
              by = c("cov_week" = "week"))
  if (anyNA(ww$ETHPRICE_raw) || anyNA(ww$T6MFF_raw))
    stop("derive_scale_constants: raw side info missing for some panel weeks")

  # RECOVER the constants that were actually used -- do not assume own-sample.
  #
  # This used to take center = mean(raw), scale = sd(raw) over the panel's own
  # rows, i.e. it assumed the snapshot had been standardized against itself.
  # That is FALSE for the corrected (tokenfix) panel by design: its covariates
  # were frozen to the PUBLISHED panel's constants (ETHPRICE 2183.1245 /
  # 1029.8069, T6MFF 0.187881 / 0.401058) precisely so shared rows would not
  # shift, while its own row set differs (120,558 vs 120,237 wallet-weeks,
  # two episodes merged). Own-sample constants therefore do not reproduce the
  # stored values and the reconstruction check failed -- which is what killed
  # the first corrected-panel cutoff run (slurm-10842744). The same
  # assumption had already bitten build_tokenfix_panel.R.
  #
  # The stored relation is exact and linear: scaled = (raw - center)/scale,
  # i.e. raw = center + scale * scaled. So regress raw ON scaled: the
  # intercept IS the center and the slope IS the scale, whichever panel the
  # snapshot was frozen against. On a genuinely own-sample panel this returns
  # mean/sd exactly, so the published behaviour is unchanged.
  recover <- function(raw, scaled, nm) {
    u <- unique(data.frame(raw = raw, scaled = scaled))
    if (nrow(u) < 2L)
      stop("derive_scale_constants: ", nm, " has < 2 distinct (raw, scaled) pairs -- cannot recover")
    if (stats::sd(u$scaled) <= 0)
      stop("derive_scale_constants: ", nm, " scaled values are constant -- cannot recover")
    cf <- stats::coef(stats::lm(raw ~ scaled, data = u))
    list(center = unname(cf[1L]), scale = unname(cf[2L]))
  }
  out <- list(ETHPRICE = recover(ww$ETHPRICE_raw, ww$ETHPRICE, "ETHPRICE"),
              T6MFF    = recover(ww$T6MFF_raw,    ww$T6MFF,    "T6MFF"))

  out$max_reconstruction_err <- max(
    abs((ww$ETHPRICE_raw - out$ETHPRICE$center) / out$ETHPRICE$scale - ww$ETHPRICE),
    abs((ww$T6MFF_raw    - out$T6MFF$center)    / out$T6MFF$scale    - ww$T6MFF))
  out$n_rows <- nrow(ww)

  # Own-sample constants for comparison. A gap here is NOT an error -- it is
  # the signature of a deliberately frozen panel -- but it should be visible
  # rather than silent, so the caller can log which regime it is in.
  out$own_sample <- list(
    ETHPRICE = list(center = mean(ww$ETHPRICE_raw), scale = stats::sd(ww$ETHPRICE_raw)),
    T6MFF    = list(center = mean(ww$T6MFF_raw),    scale = stats::sd(ww$T6MFF_raw)))
  out$frozen_vs_own_max_rel <- max(
    abs(out$ETHPRICE$center - out$own_sample$ETHPRICE$center) / max(1e-12, abs(out$own_sample$ETHPRICE$center)),
    abs(out$ETHPRICE$scale  - out$own_sample$ETHPRICE$scale)  / max(1e-12, abs(out$own_sample$ETHPRICE$scale)),
    abs(out$T6MFF$center    - out$own_sample$T6MFF$center)    / max(1e-12, abs(out$own_sample$T6MFF$center)),
    abs(out$T6MFF$scale     - out$own_sample$T6MFF$scale)     / max(1e-12, abs(out$own_sample$T6MFF$scale)))
  out
}

# Knot vectors exactly as ns(x, df = df) placed them on the primary data (the
# fit's model frame was built from that same long vector, so these ARE the
# primary basis knots).
freeze_ns_knots <- function(x, df) {
  b <- splines::ns(x, df = df)
  list(knots          = as.numeric(attr(b, "knots")),
       Boundary.knots = as.numeric(attr(b, "Boundary.knots")))
}

# ---- misc -------------------------------------------------------------------
base_wallet <- function(x) sub("_ep\\d+$", "", as.character(x))

panel_descriptives <- function(md, label) {
  ww     <- md %>% distinct(wallet, week)
  ep_len <- ww %>% count(wallet, name = "len")
  zr <- vapply(levels(md$response),
               function(k) mean(md$y[md$response == k] == 0), numeric(1))
  tibble(panel            = label,
         wallets          = dplyr::n_distinct(base_wallet(md$wallet)),
         wallet_episodes  = dplyr::n_distinct(md$wallet),
         wallet_weeks     = nrow(ww),
         stream_obs       = nrow(md),
         zero_eth_bought  = zr[["eth_bought"]],
         zero_eth_sold    = zr[["eth_sold"]],
         zero_sc_bought   = zr[["sc_bought"]],
         zero_sc_sold     = zr[["sc_sold"]],
         single_week_episodes = sum(ep_len$len == 1L),
         median_episode_weeks = stats::median(ep_len$len))
}
