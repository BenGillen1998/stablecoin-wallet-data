# Analysis code

This directory contains the Python, R, and SQL source for *Store of Value or Settlement Asset? Stablecoin Use Among Highly Active Ethereum Wallets*. The original research scripts are from the December 10, 2026 package. The three entry points below work directly with the public CSVs.

## From the public download

Run these commands from the top-level directory containing `verify.py`. Use a fresh output directory for each run. No step in this section requires BigQuery, a cluster, or a wallet address key.

### Check results and generate tables

Python 3.10 or later with the standard library is sufficient.

```sh
python verify.py
python code/tables_from_deposit.py --output build/tables
```

[verify.py](../verify.py) checks file hashes, the weekly and holding-time summaries, and inference from stored bootstrap draws. [tables_from_deposit.py](tables_from_deposit.py) writes six CSVs.

| Table | Calculation |
| --- | --- |
| 1 | Count eligible wallet-weeks, identify active assets, and summarize positive stablecoin flow and imbalance. |
| 2 | Sum dollars across wallets and divide departures and retained amounts by all recorded inflow. |
| 3 | Select the 20 bridge comparisons from the 60 fitted contrasts. One and two stars indicate adjusted p-values below 0.05 and 0.01, respectively. Each outcome has its own family of 15 pairs. |
| B.1 | Arrange observed and fitted balanced shares by specification and category, including the pooled column. |
| B.2 | Arrange fitted differences from bridges for immediate departure in percentage points and positive holding time on the log scale. |
| S1.1 | List the 22 Ethereum contracts in the order of the supplement. |

See the [results dictionary](../results/README.md) for units, denominators, and interval construction.

### Draw the figures

The [Python versions](environment/python-observed.txt) were used with Python 3.12. In a Python environment with these packages installed, run

```sh
python code/render_from_deposit.py --output build/figures
```

To select individual figures, append `--figures 3 8`, for example. [render_from_deposit.py](render_from_deposit.py) prepares inputs for the original plotting code. Figures 1 and 6 are schematics. Figures 2–5 and 7 use weekly records and descriptive summaries. Figure 8 uses the deposited event estimates and simultaneous intervals. The historical plotting precision for Ether is applied only when forming the Figure 3 display bins.

### Refit the weekly total-flow model

Use R with `glmmTMB` installed. The local checks used R 4.5.1 and glmmTMB 1.1.11.

```sh
Rscript --vanilla code/fit_weekly_panel.R
```

Append `baseline` or `events` to run one fit. [fit_weekly_panel.R](fit_weekly_panel.R) estimates a joint Gamma mixed model with separate log means and shapes for Ether and stablecoins and correlated observation-period random intercepts. The baseline fit reports five conditional mean ratios relative to bridges for Table 3. The second fit adds the six event windows and reports the stablecoin total-flow multipliers in Figure 8. Both fits use the public panel, roster, and standardized lagged covariates. The event dates come from the event results file.

The script prints refitted point estimates alongside the published values. Each fit can take several minutes. Small numerical differences can occur with a different optimizer version or row order. The script does not rerun the bootstrap, the imbalance fits, or the holding-time models.

## Original research scripts

The [run order](RUN_ORDER.md), [input requirements](DATA_ACCESS.md), and [software notes](environment/README.md) describe the larger workflow. Paths in those guides are relative to `code/`.

| Task | Source |
| --- | --- |
| Extract Ethereum data | [Native Ether traces](sql/traces.sql) and [token transfers](sql/erc20.sql) |
| Clean transfers, rank addresses, build the panel and alternative cohorts | [Data construction](analysis/data/README.md) |
| Fit activity, asset use, and positive total flow | [Reference mixed models](analysis/data/reference_models) |
| Fit three-part imbalance, standardize category predictions, bootstrap, compare event windows and distributions | [Weekly analysis](analysis/weekly/README.md) |
| Reconstruct transaction-first FIFO matches and fit censored positive durations | [Holding-time analysis](analysis/holding/README.md) and [FIFO routines](analysis/holding/transaction_fifo_20261123) |
| Fit immediate departure and compare links | [Immediate departure](analysis/holding/immediate_departure_20261123) |
| Render displays from original exports | [Figures and tables](figures/README.md) |

**Limits of the download.** The raw transfers, original address labels, frozen design and resampling objects, and joint receipt-level inputs are external. The separate wallet, token, and month summaries do not retain the joint observations needed to refit the two-part holding-time model. The original scripts check input hashes and identities. They cannot all run from this public download alone.

The public code omits the four address-level manual overrides and uses a [schema](config/wallet_roles_manual.example.csv) for independent reconstruction. Public wallet categories already reflect the manual review. The supplemental exclusion helper ranks the original sample by total recorded inflow before applying bootstrap weights. This keeps the five exclusions fixed across draws without publishing the addresses. The external daily covariate file is described in [Data access](DATA_ACCESS.md). Standardized weekly predictors are available in [calendar.csv](../weekly/calendar.csv).

## Source checks

From the repository root, with the [analysis dependencies](environment/README.md) installed, run

```sh
python code/tools/verify_package.py
python code/tools/run_checks.py --output build/checks
```

The first command checks the source manifest. The second tests syntax and selected routines on synthetic inputs, including FIFO, immediate-departure fitting, weekly standardization, and display generation. Add `--suite syntax`, `--suite weekly`, `--suite data`, `--suite holding`, or `--suite presentation` for one subset. These tests do not run the full study.

## Updating the repository

After reviewing and staging changes in Git, run `python code/tools/update_checksums.py`.
It updates `code/MANIFEST.csv` and `SHA256SUMS`. Review and stage both files,
then rerun `python verify.py` and `python code/tools/verify_package.py`.
This step is for maintainers. Readers can check the distributed hashes as downloaded.

The [MIT license](LICENSE) applies to the software and associated documentation. Data from external providers remain subject to their own terms.
