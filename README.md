# Stablecoin use among highly active Ethereum wallets

Data and analysis code for **Store of Value or Settlement Asset? Stablecoin Use Among Highly Active Ethereum Wallets** by Benjamin Gillen, Gourab Mukherjee, and Austin Pollok.

The study follows 1,000 Ethereum addresses selected by native Ether transfer activity from January 2020 through December 2024. The weekly panel measures how closely inflows and outflows match. The holding-time data summarize how quickly incoming stablecoin value leaves a wallet under transaction-first FIFO accounting.

**[Download all files](https://github.com/BenGillen1998/stablecoin-wallet-data/archive/refs/heads/main.zip)** · **[Analysis code](code/README.md)** · [Weekly data dictionary](weekly/README.md) · [Holding-time data dictionary](holding/README.md) · [Model results and intervals](results/README.md)

## Run the analysis

Start from the top-level directory of the downloaded repository. These commands use the public files and require no cloud account.

```sh
python verify.py
python code/tables_from_deposit.py --output build/tables
python code/render_from_deposit.py --output build/figures
Rscript --vanilla code/fit_weekly_panel.R
```

The first two commands use standard Python. The figure script produces all eight PDFs using the [Python packages listed here](code/environment/python-observed.txt). The R script uses `glmmTMB` to refit the weekly total-flow model with and without event indicators. It prints the fitted ratios alongside the published estimates.

The [code guide](code/README.md) covers [extraction and cleaning](code/analysis/data), [weekly models and bootstrap](code/analysis/weekly), [transaction-first FIFO and both holding-time models](code/analysis/holding), and [figures and tables](code/figures). Some research scripts require [additional inputs](code/DATA_ACCESS.md).

## Find the data

| Paper | Files | Unit |
| --- | --- | --- |
| Table 1 and Figures 3–5 | [Wallets](weekly/wallets.csv), [weekly panel](weekly/weekly.csv), [calendar](weekly/calendar.csv), [flow bins](weekly/flow_bins.csv) | 122,511 observations in 1,163 observation periods and 260 calendar weeks |
| Table 2 and Figures 2, 4, and 7 | [By wallet](holding/by_wallet.csv), [by stablecoin](holding/by_token.csv), [by month](holding/by_month.csv), [positive durations](holding/positive_duration_histogram.csv) | 642 receiving wallets, 19 tokens, 60 arrival months |
| Table 3 | [Category comparisons](results/category_comparisons.csv), [bootstrap draws](results/category_bootstrap.csv) | All 15 pairs for each of four outcomes. Select `category_b = Bridge` for the printed contrasts. |
| Figure 8 | [Event windows and results](results/market_events.csv), [flow bootstrap](results/event_flow_bootstrap.csv), [imbalance bootstrap](results/event_imbalance_bootstrap.csv) | Six events, with imbalance compared at each observation's total flow |
| Tables B.1 and B.2 | [Weekly checks](results/weekly_robustness.csv), [holding-time checks](results/holding_robustness.csv) | Estimates under alternative samples, accounting rules, and models |
| Table S1.1 | [Token contracts](token_contracts.csv) | Historical and current study contracts plus Wrapped Ether |

Figures 1 and 6 illustrate examples. The weekly panel uses complete calendar weeks and a one-dollar transfer threshold. The receipt reconstruction covers the full study window and includes small receipts, so its incoming dollar total and count of receiving wallets differ. The two data dictionaries explain the distinction.

## Check the numbers

After extracting the archive, run the following in its top-level directory with Python 3.10 or later. The check uses the standard library and reads only the downloaded files.

```sh
python verify.py
```

The script checks file integrity, reconstructs the weekly and holding-time summaries, and recomputes category and event intervals from the released statistics. It checks the baseline rows of both sensitivity tables. The other sensitivity rows report estimates from separate runs.

For example, the following query computes the observed balanced share in DuckDB.

```sql
SELECT count(*) AS active_wallet_weeks,
       sum(CASE WHEN stablecoin_imbalance < 0.1 THEN 1 ELSE 0 END) AS balanced_weeks,
       round(100 * avg(CASE WHEN stablecoin_imbalance < 0.1 THEN 1 ELSE 0 END), 1)
         AS balanced_pct
FROM read_csv_auto('weekly/weekly.csv')
WHERE stablecoin_imbalance IS NOT NULL;
```

The result is 34,811 balanced observations out of 49,617 stablecoin-active wallet-weeks (70.2%). Weighting by received dollars, 76.3% of inflow leaves within 24 hours and 97.9% within seven days.

## Scope and provenance

This repository contains the weekly panel, holding-time summaries, estimates, bootstrap outputs, and analysis source. The table and figure scripts use stored estimates for fitted results. The complete workflow from raw transfers to all model fits requires additional files, including receipt-level allocations and frozen intermediate objects. The published holding-time summaries alone cannot refit the two holding-time components.

- The underlying Ethereum traces and ERC-20 transfers come from the [public Ethereum dataset on BigQuery](https://console.cloud.google.com/bigquery?p=bigquery-public-data&d=crypto_ethereum&page=dataset). The study values each stablecoin unit at USD 1 throughout. Token amounts use the decimal scales in `token_contracts.csv`. The `is_weth` flag identifies Wrapped Ether, which contributes to Ether activity.
- Wallet categories use public Etherscan name tags from the [account](https://github.com/brianleect/etherscan-labels/blob/35bf798c2d9e39e82931994cb559a102c32903e4/data/etherscan/combined/combinedAccountLabels.json), [token](https://github.com/brianleect/etherscan-labels/blob/2dec0bc51da17dc3f4fa56881cb14b7401c0dd36/data/etherscan/combined/combinedTokenLabels.json), and [address](https://github.com/dawsbot/eth-labels/blob/3446e22d803b399aae93945ddbdd474c8d60297b/data/csv/accounts.csv) compilations, supplemented by manual review. Appendix C describes classification and cleaning.
- Study IDs are randomly assigned and shared across the weekly and holding-time files. The address key and individual name tags are withheld. Activity on a public ledger can be distinctive enough to permit matching. A wallet represents a blockchain address and may serve several customers or belong to an entity controlling multiple addresses.
- The summaries use transaction-first accounting, and the weekly panel uses exact equality for zero imbalance. The paper's robustness tables also report other choices. Terms governing the original data remain with their respective providers.

The [MIT license](code/LICENSE) covers the software and its documentation. It does not grant rights to third-party data.

When citing this deposit, include the paper title, authors, repository URL, and the release tag or commit you used.
