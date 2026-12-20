# Weekly panel

The files are UTF-8 CSVs with headers. A blank imbalance means the wallet had zero total flow in that asset during that week. A recorded imbalance of zero means positive, exactly offsetting flows.

## Wallets and time

- `wallets.csv` has one row per `wallet_id` and its assigned `category`. The six categories are Centralized exchange, Market maker, DeFi/token contracts, Bridge, Other identified, and Unidentified. A study ID carries no information about activity rank.
- `weekly.csv` has one row per observed pair of `wallet_id` and `week_start`. Join to `wallets.csv` by `wallet_id` and to `calendar.csv` by `week_start`. A left join to `../holding/by_wallet.csv` keeps wallets without stablecoin receipts. That file has one row per receiving wallet. Summing its values after joining them to the weekly rows would count the same receipts repeatedly.
- `week_start` is Monday in UTC (YYYY-MM-DD). The first of 260 complete weeks begins on January 6, 2020, and the last begins on December 23, 2024. The wider study window runs from January 1, 2020 to January 1, 2025.
- `period_id` identifies a continuous observation period for one wallet. A gap of at least 28 weeks without recorded activity in either asset separates periods. The panel retains shorter inactive gaps within periods. Weeks outside the periods are absent. `age_weeks` counts weeks since the start of that period, beginning at zero.

## Amounts and imbalance

| Columns in `weekly.csv` | Definition |
| --- | --- |
| `ether_in_usd`, `ether_out_usd` | Incoming and outgoing Ether, including WETH, valued at weekly dollar prices |
| `stablecoin_in_usd`, `stablecoin_out_usd` | Incoming and outgoing dollar amounts pooled across the 19 stablecoins at par |
| `ether_imbalance`, `stablecoin_imbalance` | Absolute net flow divided by total flow for the indicated asset, on [0, 1] |

Total flow equals inflow plus outflow. An asset is active when its total flow is positive. A wallet-week is active if at least one asset is active. Both-asset use is defined among active weeks, and stablecoin-only use is compared with Ether-only use among single-asset weeks.

The one-dollar cutoff applies to individual transfer legs before weekly aggregation. Wallet selection counts eligible native Ether transfers, retaining wrapping legs. Weekly Ether outcomes omit native Ether legs against the WETH contract except for that contract's own activity. The analysis excludes DELEGATECALL traces. Original floating-point values are retained. Use the supplied imbalance fields for endpoint counts to avoid turning small positive differences into zeros through rounding.

The primary definition of balance is imbalance strictly below 0.1, including zero. With stablecoin activity there are 4,427 exactly offsetting weeks and 4,514 one-sided weeks. In the weekly panel 635 wallets have stablecoin activity, including 634 that receive stablecoins. The full-window holding-time analysis includes 642 recipients.

## Calendar predictors

`calendar.csv` supplies the standardized predictors used in the weekly model. Both fields already incorporate the one-week lag. Join on the same Monday without shifting the dates again.

- `ether_price_lag_z` is the standardized lagged Ether price predictor, derived from Gemini price data. Weekly Ether valuation uses a separate dollar conversion series.
- `rate_spread_lag_z` is the standardized lagged spread between the six-month Treasury bill rate and the federal funds rate ([FRED T6MFF](https://fred.stlouisfed.org/series/T6MFF)).

## Figure 3

The 20 rows of `flow_bins.csv` summarize stablecoin-active wallet-weeks ranked by total stablecoin flow. Each row contains approximately 5% of those observations. `bin` runs from 1 to 20, `percentile_lo` and `percentile_hi` give the percentile limits, and `flow_min_usd` and `flow_max_usd` are the smallest and largest observed totals in the group.

The four counts sum to `observations`. With I denoting imbalance, the columns correspond to `exactly_offsetting` (I = 0), `low_positive` (0 < I < 0.1), `high_interior` (0.1 ≤ I < 1), and `one_sided` (I = 1). The first two counts together give balanced weeks.
