#!/usr/bin/env Rscript
# ============================================================
# build_eth_price_weekly.R -- memo 6.1/D1 + 6.3 A1: the contemporaneous
# weekly ETH-USD price series, defined ONCE. [NOW]
#
#   Rscript build_eth_price_weekly.R      (run from most_active/memo_now/)
#
# DEFINITION (see usd_conversion_conventions.md, which this script
# implements):
#   week t (Monday-UTC bin, the paper's binning) ->
#   VWAP_t = sum over the 7 UTC days of quote (USD[T]) volume
#          / sum over the 7 UTC days of base (ETH) volume
#   from Binance ETHUSDT daily klines (deepest ETH spot market over the
#   window; quote/base ratio makes this the exact VWAP of all Binance
#   trades in the week, not an average of closes).
# CROSS-CHECK: Coinbase ETH-USD daily candles (a true-USD venue, so it
#   also guards the USDT-quote caveat), weekly typical-price-weighted mean
#   sum(TP_d * vol_d)/sum(vol_d), TP = (H+L+C)/3.
# This series is CONTEMPORANEOUS week-t price -- deliberately NOT the
# model's one-week-lagged standardized ETHPRICE covariate.
#
# Cached: skips the fetch when out/eth_price_weekly.csv exists
# (FORCE_PRICE_FETCH=1 to refetch). Asserts: all 260 panel weeks present,
# 7 days per week, no NAs; reports max |log(binance/coinbase)|.
# ============================================================

source("now_lib.R")
suppressMessages({ library(curl); library(jsonlite); library(lubridate) })

out_csv <- file.path(OUT_DIR, "eth_price_weekly.csv")
if (file.exists(out_csv) && Sys.getenv("FORCE_PRICE_FETCH") != "1") {
  stamp(paste("price series already on disk:", out_csv, "(FORCE_PRICE_FETCH=1 to refetch)"))
  quit(save = "no", status = 0)
}

DAY0 <- as.Date("2019-12-30"); DAY1 <- as.Date("2025-01-05")   # margin around panel weeks
WEEK_MIN <- as.Date("2020-01-06"); WEEK_MAX <- as.Date("2024-12-23")

fetch_json <- function(url) {
  h <- new_handle(timeout = 60)
  fromJSON(rawToChar(curl_fetch_memory(url, handle = h)$content),
           simplifyVector = TRUE)
}

# ---- Binance ETHUSDT daily klines (paged, 1000/call) ------------------------
stamp("fetching Binance ETHUSDT 1d klines ...")
bn <- list(); t0 <- as.numeric(as.POSIXct(paste(DAY0, "00:00:00"), tz = "UTC")) * 1000
repeat {
  u <- sprintf("https://data-api.binance.vision/api/v3/klines?symbol=ETHUSDT&interval=1d&startTime=%.0f&limit=1000", t0)
  k <- fetch_json(u)
  if (!length(k)) break
  bn[[length(bn) + 1]] <- k
  last_open <- as.numeric(k[nrow(k), 1])
  t0 <- last_open + 86400 * 1000
  if (as.Date(as.POSIXct(last_open / 1000, tz = "UTC")) >= DAY1 || nrow(k) < 1000) break
  Sys.sleep(0.4)
}
bn <- do.call(rbind, bn)
binance <- tibble(
  day   = as.Date(as.POSIXct(as.numeric(bn[, 1]) / 1000, tz = "UTC")),
  base  = as.numeric(bn[, 6]),        # kline col 6 (1-indexed): base volume
  quote = as.numeric(bn[, 8]),        # col 8: quote asset volume
  close = as.numeric(bn[, 5])) %>%
  filter(day >= DAY0, day <= DAY1)
stamp(sprintf("binance days: %d (%s .. %s)", nrow(binance), min(binance$day), max(binance$day)))

# ---- Coinbase ETH-USD daily candles (paged, 300/call) -----------------------
stamp("fetching Coinbase ETH-USD daily candles ...")
cb <- list(); s <- DAY0
while (s <= DAY1) {
  e <- min(s + 299, DAY1)
  u <- sprintf("https://api.exchange.coinbase.com/products/ETH-USD/candles?granularity=86400&start=%sT00:00:00Z&end=%sT00:00:00Z", s, e)
  k <- fetch_json(u)                       # rows: [time, low, high, open, close, volume]
  if (length(k)) cb[[length(cb) + 1]] <- k
  s <- e + 1; Sys.sleep(0.4)
}
cb <- do.call(rbind, cb)
coinbase <- tibble(
  day  = as.Date(as.POSIXct(as.numeric(cb[, 1]), tz = "UTC")),
  low  = as.numeric(cb[, 2]), high = as.numeric(cb[, 3]),
  close = as.numeric(cb[, 5]), vol = as.numeric(cb[, 6])) %>%
  distinct(day, .keep_all = TRUE) %>% filter(day >= DAY0, day <= DAY1) %>%
  mutate(tp = (high + low + close) / 3)
stamp(sprintf("coinbase days: %d (%s .. %s)", nrow(coinbase), min(coinbase$day), max(coinbase$day)))

# ---- weekly Monday-UTC bins (the paper's binning) ---------------------------
wk <- function(d) floor_date(d, "week", week_start = 1)
bw <- binance %>% mutate(week = wk(day)) %>% group_by(week) %>%
  summarise(n_days = dplyr::n(), vwap_usd = sum(quote) / sum(base),
            base_vol_eth = sum(base), quote_vol_usd = sum(quote),
            close_last = close[which.max(day)], .groups = "drop")
cw <- coinbase %>% mutate(week = wk(day)) %>% group_by(week) %>%
  summarise(n_days_cb = dplyr::n(),
            vwap_coinbase = sum(tp * vol) / sum(vol), .groups = "drop")

weekly <- bw %>% left_join(cw, by = "week") %>%
  filter(week >= WEEK_MIN, week <= WEEK_MAX) %>%
  mutate(log_ratio_bn_cb = log(vwap_usd / vwap_coinbase))

# ---- asserts ---------------------------------------------------------------
stopifnot(nrow(weekly) == 260,
          all(weekly$n_days == 7), all(weekly$n_days_cb == 7),
          !anyNA(weekly$vwap_usd), !anyNA(weekly$vwap_coinbase))
stamp(sprintf("cross-check: max |log(binance VWAP / coinbase TP-wtd)| = %.4f (%.2f%%)",
              max(abs(weekly$log_ratio_bn_cb)),
              100 * (exp(max(abs(weekly$log_ratio_bn_cb))) - 1)))
if (max(abs(weekly$log_ratio_bn_cb)) > 0.01)
  warning("binance/coinbase weekly disagreement exceeds 1% somewhere -- ",
          "inspect log_ratio_bn_cb before using; likely a USDT-quote episode.")

con <- file(out_csv, "w")
writeLines(c(
  sprintf("# build_eth_price_weekly.R | run: %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
  "# vwap_usd: Binance ETHUSDT weekly VWAP = sum(quote vol)/sum(base vol), Monday-UTC bins",
  "# vwap_coinbase: Coinbase ETH-USD weekly typical-price-weighted mean (cross-check)",
  "# CONTEMPORANEOUS week-t price; NOT the model's lagged standardized covariate",
  "# definition doc: usd_conversion_conventions.md"), con)
write.csv(weekly, con, row.names = FALSE)
close(con)
stamp(sprintf("wrote %s (%d weeks; first %.2f USD, last %.2f USD)",
              out_csv, nrow(weekly), weekly$vwap_usd[1], weekly$vwap_usd[nrow(weekly)]))
