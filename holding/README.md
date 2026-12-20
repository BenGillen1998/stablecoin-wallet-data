# Reconstructed stablecoin holding times

These data summarize receipts at the 642 sample wallets that received stablecoins during 2020–2024. Each amount ending in `_usd` is measured in US dollars, valuing each token at one dollar throughout. The four CSVs give different views of the same inflows. Adding totals across files would double count the receipts.

## Accounting

We match inflows and outflows separately for each wallet and token. Transfers in the same transaction are matched first. Remaining outflows draw on opening inventory and then on outstanding receipts in first-in, first-out order. Opening inventory has no observed arrival time and contributes no receipt to these summaries. Durations use block timestamps, so a match between different transactions in the arrival block can also have zero duration. Transfers record amounts and times. The links between receipts and departures are reconstructed.

## Wallet and token summaries

- `by_wallet.csv` has one row per receiving wallet. The pseudonymous `wallet_id` joins to the weekly data via the same study identifier. Wallets with no recorded inflows are absent. These IDs do not establish ownership, and distinctive public on-chain activity may permit reidentification.
- `by_token.csv` has one row per `token` symbol. `receiving_wallets` counts distinct sample wallets receiving that token. A wallet may receive several tokens, so the counts overlap.

| Column | Definition |
| --- | --- |
| `inflow_usd` | All recorded incoming value, including amounts held at the end of observation. Each receipt counts separately. |
| `same_transaction_usd` | Amount matched to an outflow within the same transaction. This is a subset of immediate departures. Available by wallet and arrival month. |
| `immediate_usd` | Amount matched to an outflow in the arrival block. |
| `later_departure_usd` | Amount matched to an outflow after the arrival block and before observation ended. |
| `censored_usd` | Amount remaining at the end of observation. The departure time is unknown. |
| `unallocated_usd` | Residual receipt value excluded from duration calculations after the accounting check. Available by wallet. Across the entire sample this totals less than one cent. |
| `within_1h_usd`, `within_24h_usd`, `within_7d_usd` | Cumulative value observed to depart within 1, 24, or 168 hours of receipt, inclusive. All three include immediate departures. |
| `median_matched_hours` | Dollar-weighted median duration of observed departures in hours. Includes zero durations and excludes right-censored amounts. A blank means no observed departure. The model in Table 3 estimates a different quantity, the conditional median among positive holding times. |

To reproduce Table 2, sum each dollar column across wallets and divide by total recorded inflow. Multiplying by 100 gives percentages. For example, the 7-day share is 97.9%. For Figure 7 apply the same calculation within each wallet category. The second segment is the 7-day share minus the 24-hour share. The remainder includes later departures and amounts with incomplete follow-up. Late receipts can have less than seven days of observation.

The immediate, later, censored, and unallocated amounts account for total inflow up to rounding. The three cumulative horizon columns overlap. Dollar values in different tables were aggregated independently, so totals can differ by a few cents.

## Arrival months

`by_month.csv` groups the same receipts by their arrival month in UTC (`arrival_month`, YYYY-MM). The 60 rows cover January 2020 through December 2024. The immediate and same-transaction shares use the corresponding dollar columns divided by the month's total inflow.

## Positive durations

`positive_duration_histogram.csv` groups amounts held beyond the arrival block by wallet `category` and duration. For observed departures the duration measures time to departure. For censored portions it measures follow-up from receipt to study end. The original summaries round log hours on a natural-log grid of width 0.02 before grouping them into bins of width 0.1 on the base-10 log scale.

- `log10_hours_lo` and `log10_hours_hi` are the lower (inclusive) and upper (exclusive) limits in base-10 log hours. For instance, the interval [1, 1.1) covers approximately 10 to 12.59 hours on the rounded scale.
- `completed_usd` and `censored_usd` give the respective dollar values in the bin. Censored amounts are included at their observed follow-up, without counting them as departures.
- `completed_pieces` and `censored_pieces` count portions of inflows. A single receipt can be split across several portions.

Bins without observations are omitted. Summing across categories gives the pooled distribution. Zero-duration departures appear in the other files. The summaries do not retain the full cross-classification of wallet, token, arrival week, and duration needed to refit the two-part holding-time model.
