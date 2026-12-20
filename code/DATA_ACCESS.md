# Data access and required inputs

The [quick start](README.md) uses the public CSVs in the repository. The
remaining instructions concern reconstruction from source records and the
original research scripts. Those scripts expect additional inputs in their
original formats. A published summary CSV cannot substitute for a fit object
or a joint receipt-level dataset.

## Ethereum records

Use Google BigQuery's public dataset `bigquery-public-data.crypto_ethereum`.
`sql/erc20.sql` and `sql/traces.sql` retain the original extraction queries,
with `{{GCS_BUCKET}}` replacing the destination. Use your own bucket and Google
Cloud project. Queries are billed by bytes scanned; inspect a dry-run estimate
before execution. They use inclusive `BETWEEN` bounds from 2017-01-01 through
2025-01-01. The trace query keeps `status = 1`; the ERC-20 query has no
transaction-status predicate or transaction-table join. The analysis selects
its study weeks later. Do not change these queries while claiming the original
extraction provenance.

The original extracts occupy approximately 2 TB; deduplicated records and
temporary files require more space. Their export timestamp and billed job
metadata were not recorded. Public tables may subsequently change.

The original deduplication key omitted log index. The current correction
sources infer genuine repeated transfer multiplicities using the export's join
factors and restore historical TUSD/sUSD contract transfers. These stages are
in `analysis/data/corrections/`, followed by raw-imbalance preparation in
`analysis/weekly/`. `config/token_scale_conventions.csv` lists all 22 contract
identifiers used in the current manuscript. No epsilon recoding is used in the
final weekly outcome. The one-dollar transfer threshold is retained.

## Wallet labels

Download the public Etherscan name-tag compilations at their frozen commits:

| Repository | Commit | File |
|---|---|---|
| brianleect/etherscan-labels | 35bf798c2d9e39e82931994cb559a102c32903e4 | data/etherscan/combined/combinedAccountLabels.json |
| brianleect/etherscan-labels | 2dec0bc51da17dc3f4fa56881cb14b7401c0dd36 | data/etherscan/combined/combinedTokenLabels.json |
| dawsbot/eth-labels | 3446e22d803b399aae93945ddbdd474c8d60297b | data/csv/accounts.csv |

`python tools/fetch_labels.py /external/label-cache` retrieves and checks these
files. The actual category loader is
`analysis/data/legacy_core/wallet_roles.R`. The [public roster](../weekly/wallets.csv) already includes the four manually
assigned classifications. The address-level overrides and name tags are
withheld. A reconstruction with independent labels can use the schema in
`config/wallet_roles_manual.example.csv` and pass its own completed file as
`MANUAL_CSV` to `p6_apply_manual.R`. Do not use the empty template as data.
External sources retain their own terms.

## Prices and covariates

`analysis/data/legacy_core/build_eth_price_weekly.R` reconstructs weekly ETH/USD
conversion prices from public Binance daily ETHUSDT candles, with a Coinbase
check. Model covariates use the FRED series T6MFF and daily Ether prices derived
from hourly Gemini bars. The public [calendar](../weekly/calendar.csv) supplies the lagged and
standardized inputs used in the fits. `config/covariate_scaling.csv` records
the scaling constants. The daily file `2026_02_04_side_inf.rds` is external.
Its historical MD5 was `af4a8fa425f4f1ca7969f96798252fdc`. The original Gemini
download source was not recorded. See `analysis/data/legacy_core/side_inf_rebuild.R`
for the reconstruction with external prices and rates. Substituting another
price series can change the results.

## Prepared inputs and exact replay

The executed analysis uses intermediate objects in addition to the public
extracts: the corrected full panel, frozen spline/model metadata, resampling
sample-row identities, reconstructed amount tables, and some earlier ranking
and comparison objects. The current scripts verify their recorded hashes and
design identities before fitting. These guards are retained in the package;
missing inputs cause an error rather than an automatic fallback.

The acquisition/construction source is included, but the complete sequence from
fresh public exports to all those frozen intermediate objects has not been
validated here. These files are not a separate public download in this release.
See `analysis/data/README.md`, the weekly/holding READMEs and
`RELEASE_STATUS.json` before attempting full replication. Do not interpret the
synthetic tests or an integrity check as evidence of a full-population rerun.

## Directory conventions

- `STABLECOIN_CODE_ROOT`: the absolute path to this repository’s `code/` directory.
- `STABLECOIN_EXTRACT_ROOT`: external source tree containing `eth/` exports.
- `STABLECOIN_DATA_ROOT`: external prepared analysis tree corresponding to
  `graph/most_active_wallets`, including the named intermediate/result folders.
- `STABLECOIN_REFERENCE_ROOT`: external earlier reference-model tree
  corresponding to `frequentist_condRE_gamma_tokenfix`.
- `STABLECOIN_ARCHIVE_ROOT`: external `jobs/` and `research/` subtrees for
  historical comparison objects and compact result/template inputs; see the
  weekly and holding lane input contracts. `STABLECOIN_RESEARCH_ROOT` can
  override its `research/` subtree for an existing analysis checkout.
- `STABLECOIN_OUTPUT_ROOT`: a new output directory, separate from all inputs.

Lanes additionally expose individual input paths or JSON input maps. None of
these environment variables authorizes overwriting certified research inputs.
