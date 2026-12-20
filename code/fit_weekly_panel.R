#!/usr/bin/env Rscript
# From the repository root, run Rscript --vanilla code/fit_weekly_panel.R
# Optionally append "baseline" or "events" to run just one fit.
# Requires glmmTMB and the splines package bundled with R.
#
# Refit the positive total-flow component of the weekly model. The reported
# comparisons are conditional mean ratios for stablecoin-active wallet-weeks.
# This script estimates point values only. It does not resample wallets.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 1L || (length(args) && !args[1L] %in% c("baseline", "events"))) {
  stop("Usage: Rscript code/fit_weekly_panel.R [baseline|events]")
}
suppressPackageStartupMessages(library(glmmTMB))
weekly <- read.csv("weekly/weekly.csv")
calendar <- read.csv("weekly/calendar.csv")
wallets <- read.csv("weekly/wallets.csv")
stopifnot(!anyDuplicated(wallets$wallet_id), !anyDuplicated(calendar$week_start),
          !is.unsorted(calendar$week_start))
week <- match(weekly$week_start, calendar$week_start)
wallet <- match(weekly$wallet_id, wallets$wallet_id)
stopifnot(!anyNA(week), !anyNA(wallet))

# Each asset contributes one response in weeks with positive flow in that
# asset. Weeks with both assets contribute two responses in the same period.
ether <- weekly$ether_in_usd + weekly$ether_out_usd
stable <- weekly$stablecoin_in_usd + weekly$stablecoin_out_usd
stopifnot(all(is.finite(ether) & ether >= 0),
          all(is.finite(stable) & stable >= 0))
e <- which(ether > 0)
s <- which(stable > 0)
idx <- c(e, s)
categories <- c("Unidentified", "Centralized exchange", "Market maker",
                "DeFi/token contracts", "Bridge", "Other identified")
d <- data.frame(
  amount_millions = c(ether[e], stable[s]) / 1e6,
  asset = factor(rep(c("Ether", "Stablecoin"), c(length(e), length(s)))),
  role = factor(wallets$category[wallet[idx]], levels = categories),
  period = factor(weekly$period_id[idx]),
  price = calendar$ether_price_lag_z[week[idx]],
  spread = calendar$rate_spread_lag_z[week[idx]]
)
# Set the knots on the entire weekly panel, including inactive weeks.
d$CAL <- splines::ns(week, df = 10)[idx, , drop = FALSE]
d$TEN <- splines::ns(weekly$age_weeks, df = 6)[idx, , drop = FALSE]
stopifnot(!anyNA(d))
message(length(e), " Ether and ", length(s), " stablecoin observations in ",
        nlevels(d$period), " observation periods.")

# Both assets have their own intercept, slopes, and Gamma shape. The two
# random intercepts within an observation period have unrestricted covariance.
baseline <- amount_millions ~ 0 + asset + asset:CAL + asset:TEN +
  asset:price + asset:spread + asset:role + us(0 + asset | period)
fit_flow <- function(formula, data) {
  fit <- glmmTMB(formula, data = data, family = Gamma(link = "log"),
                 dispformula = ~ 0 + asset,
                 control = glmmTMBControl(optCtrl = list(iter.max = 10000,
                                                         eval.max = 10000)))
  max_grad <- max(abs(fit$sdr$gradient.fixed))
  if (!isTRUE(fit$fit$convergence == 0L) || !isTRUE(fit$sdr$pdHess) ||
      !is.finite(max_grad) || max_grad > 1) {
    stop("Fit failed checks: optimizer code ", fit$fit$convergence,
         ", positive definite Hessian ", fit$sdr$pdHess,
         ", maximum absolute gradient ", max_grad)
  }
  fixef(fit)$cond
}

if (!length(args) || args[1L] == "baseline") {
  message("Fitting the weekly total-flow model without event indicators...")
  coefs <- fit_flow(baseline, d)
  # Unidentified is the coding reference. Subtract the bridge coefficient
  # before exponentiating to obtain the ratios used in the paper.
  beta <- setNames(c(0, coefs[paste0("assetStablecoin:role", categories[-1])]),
                   categories)
  groups <- c(setdiff(categories, c("Bridge", "Unidentified")), "Unidentified")
  ratios <- exp(beta[groups] - beta["Bridge"])
  stopifnot(all(is.finite(ratios)))
  stored <- read.csv("results/category_bootstrap.csv")
  point <- subset(stored, outcome == "mean_total_flow" & draw_id == 0)
  ref <- setNames(point$value, point$category)
  print(data.frame(category = groups, ratio_to_bridge = ratios,
                   published = exp(ref[groups] - ref["Bridge"])),
        row.names = FALSE, digits = 7)
}

if (!length(args) || args[1L] == "events") {
  message("Refitting with asset-specific coefficients for all event windows...")
  events <- read.csv("results/market_events.csv")
  # Only the window boundaries define the regressors. The ratio column is
  # used for comparison after fitting. Both dates are included week starts.
  monday <- weekly$week_start[idx]
  d$EV <- vapply(seq_len(nrow(events)), function(i) {
    as.numeric(monday >= events$first_monday[i] & monday <= events$last_monday[i])
  }, numeric(nrow(d)))
  colnames(d$EV) <- events$event_id
  stopifnot(all(colSums(d$EV[d$asset == "Stablecoin", , drop = FALSE]) ==
                  events$active_wallet_weeks))
  coefs <- fit_flow(update(baseline, . ~ . + asset:EV), d)
  ratios <- exp(coefs[paste0("assetStablecoin:EV", events$event_id)])
  stopifnot(all(is.finite(ratios)))
  print(data.frame(event = events$event, ratio_to_calendar_baseline = ratios,
                   published = events$flow_ratio), row.names = FALSE, digits = 7)
}
