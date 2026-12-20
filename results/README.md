# Model estimates and robustness checks

These CSV files contain estimates for Table 3, Figure 8, and Tables B.1 and B.2. Values retain the precision of the model exports before typesetting. All confidence limits target 95% simultaneous coverage within the indicated family. Resampling whole wallets within categories leaves the observed calendar fixed. The intervals do not incorporate common calendar shocks or dependence between linked addresses.

## Table 3

### `category_comparisons.csv`

All 15 unordered category pairs for each of four outcomes give 60 rows. Select `category_b = Bridge` for the 20 estimates printed in Table 3. Each row compares `category_a` (A) with `category_b` (B).

| `outcome` | `unit` | Meaning of `estimate` |
| --- | --- | --- |
| `mean_total_flow` | `ratio` | A / B for mean total stablecoin flow in active weeks at common predictor settings |
| `balanced_probability` | `percentage_points` | 100 × (A − B) for the fitted probability of weekly imbalance below 0.1 |
| `immediate_departure_probability` | `percentage_points` | 100 × (A − B) for the fitted probability of departure in the arrival block |
| `median_positive_holding_time` | `ratio` | A / B for median holding time among amounts remaining beyond the arrival block, holding stablecoin and arrival week fixed |

For the balanced probability, each category is evaluated over the same set of stablecoin-active wallet-weeks with equal weights, integrating over observation-period random intercepts. For immediate departure, each category is evaluated over the same dollar-weighted mix of stablecoins and arrival weeks.

- `lower` and `upper` bound the estimate on its displayed scale. Differences in probabilities are bounded at ±100 percentage points.
- `adjusted_p` is the two-sided bootstrap p-value adjusted across all category pairs for this outcome. The null value is 1 for a ratio and 0 for a difference.
- `bootstrap_draws` is the number of retained wallet bootstrap samples (500). `family_size` is the number of simultaneous comparisons (15). Each outcome has its own family.

### `category_bootstrap.csv`

The 12,024 rows are indexed by `outcome`, `draw_id`, and `category`. For each outcome the six rows at `draw_id = 0` contain the full-sample estimates. The other IDs identify 500 retained resamples. Weekly draw IDs can have gaps because the original IDs were preserved. Compare categories within an outcome using the same ID. IDs across weekly and holding-time analyses do not identify the same resample.

The `scale` column identifies how to use `value`. For `log_coefficient`, the unidentified category is set to zero. Exponentiate the difference between two coefficients to obtain their ratio. For `probability`, the values are standardized fitted probabilities from 0 to 1. Multiply the difference by 100 to obtain percentage points.

To reconstruct simultaneous intervals, work first with the 15 pairwise differences on the stored scale. Divide each draw's deviation from the corresponding full-sample difference by the sample standard deviation of that difference across draws. For each draw take the maximum absolute value across the 15 pairs. The 476th smallest maximum is the critical value. Add and subtract this critical value times each pair's bootstrap standard deviation, then transform the limits to the reported units. For each pair, count the maxima at least as large as the absolute full-sample difference divided by its bootstrap standard deviation. Add one to this count and divide by 501 to reproduce `adjusted_p`.

## Table B.1

### `weekly_robustness.csv`

Each row reports the balanced percentage (`balanced_pct`, on a 0–100 scale) for one `specification` and `category`, giving 84 rows. Weekly imbalance is the absolute difference between inflow and outflow divided by their sum. A stablecoin-active wallet-week is balanced if its imbalance is strictly below `imbalance_threshold`.

| `panel` | `estimand` | Interpretation |
| --- | --- | --- |
| Baseline | observed | Selected 1,000 wallets ranked by native Ether transfer activity |
| A | observed | Alternative samples based on lower Ether ranks, stablecoin activity, combined activity ranks, or stablecoin transfer value |
| B | observed | No one-dollar filter, or an alternative threshold for classifying balanced weeks |
| C | standardized | Fitted probabilities using four imbalance distributions, each standardized over the baseline wallet-weeks |

For observed rows, `All` pools the eligible stablecoin-active wallet-weeks in that specification. For panel C, `All` averages the standardized category probabilities using each category's share of baseline stablecoin-active wallet-weeks.

## Table B.2

### `holding_robustness.csv`

The 60 rows report point estimates for five categories under 12 specifications. `category` is compared with `reference` (Bridge). `immediate_difference_pp` is the fitted difference in immediate-departure probabilities in percentage points. `positive_log_median_ratio` is the category coefficient minus the bridge coefficient in the positive-duration model. Exponentiating yields the median ratio in Table 3 for the baseline.

The `panel` and `specification` columns identify each check.

- **Baseline** uses transaction-first FIFO, a logit link for immediate departure, and a lognormal model for positive holding times.
- **A** excludes the five largest recipients by inflow or the largest wallets within a category by positive-duration dollar weight.
- **B** changes how receipts are matched to outflows. Block-priority FIFO, LIFO, and proportional allocation all match within transactions and then within blocks before using earlier balances. The LIFO and proportional rows therefore change both within-block priority and residual allocation relative to the baseline. Age priority draws on the oldest available receipts without reserving same-transaction matches.
- **C** changes the link for immediate departure, leaving the model for positive holding times unchanged.
- **D** changes the distribution of positive holding times, leaving the immediate-departure model unchanged.

## Figure 8

### `market_events.csv`

One row per market event. `event_id` (E1–E6) links to the bootstrap file, and `event` gives the figure label. `first_monday` and `last_monday` are inclusive week starts in YYYY-MM-DD format. The last week runs through the Sunday following `last_monday`. `weeks` counts calendar weeks and `active_wallet_weeks` counts stablecoin-active observations in the window.

- **Panel (a)** reports `flow_ratio`, the event-to-baseline ratio of conditional mean total stablecoin flow. `flow_ratio_lower` and `flow_ratio_upper` are simultaneous limits. On the natural-log scale the half-width equals `log_flow_bootstrap_sd` times `flow_critical_value`. The sup-t adjustment uses `flow_bootstrap_draws` (500) over `flow_family_size` (24 coefficients, comprising the total-flow and three imbalance coefficients for each event). The file provides the estimated critical value and standard deviations.
- **Panel (b)** reports `imbalance_change_pp`, the event minus fitted baseline difference in mean imbalance in percentage points, at each wallet-week's observed total flow. Eligible wallet-weeks receive equal weight. `imbalance_lower_pp` and `imbalance_upper_pp` are Bonferroni-adjusted percentile limits using `imbalance_bootstrap_draws` (5,000) and `imbalance_family_size` (six events). These are changes in mean imbalance, a different outcome from the probability of balanced flows in Table 3.

### `event_imbalance_bootstrap.csv`

One row per `draw_id` for 5,000 bootstrap samples. The E1 through E6 columns give recomputed fixed-flow changes in mean imbalance in percentage points for each event in that draw. Taking each column's quantiles at 0.025/6 and 1 − 0.025/6 with linear interpolation (R type 7) reproduces the panel (b) limits.

### `event_flow_bootstrap.csv`

Each of the 500 retained rows contains the six event coefficients (E1?E6) on the log mean total-flow scale for that wallet resample. The original draw IDs can have gaps. The sample standard deviation of each column gives the corresponding standard error in panel (a). The remaining 18 coefficient draws for the three imbalance components are unavailable in this release. Use the supplied 24-coefficient critical value to reproduce the simultaneous limits.
