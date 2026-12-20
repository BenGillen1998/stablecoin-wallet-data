# Holding-time source workflow

These scripts implement the holding-time analysis as of December 10, 2026. The primary accounting is transaction-first FIFO (`OLDER_TX`),
with a dollar-weighted immediate-departure logit model and a censored lognormal
positive-duration AFT model. These models use category, token and a frozen
four-degree-of-freedom arrival-week spline, without a wallet random intercept.
Epsilon recoding is a weekly-response choice; it never changes these holding
fits. The immediate and positive components retain the same wallet draws.

This is an updated source package, **not a certified fresh-input reproduction**.
The executed workflows retain checks against archived prepared states, fits and
comparison tables. The public CSVs contain summaries and estimates. The original prepared objects are external. Path
parameterization makes the source relocatable, but does not eliminate those
dependencies or make old RDS files containing absolute paths portable. Do not
remove hash, sample-identity, numerical or fit-acceptance checks to force a run.

## Layout

| Directory | Role |
|---|---|
| `transaction_fifo_20261123/baseline` | Exact sufficient-statistic lognormal fitting, original 500 wallet draws and merger |
| `transaction_fifo_20261123/supplemental` | Piece reconstruction, wallet-preserving duration bins, duration-family and exclusion refits, timing summaries and inference |
| `transaction_fifo_20261123/audit` | Independent sequential-FIFO oracle and block-batching equivalence conditions |
| `immediate_departure_20261123/aggregation` | Full receipt-dollar denominators for both accounting rules |
| `immediate_departure_20261123/model_v2` | Accepted zero-duration model, including exact boundary probabilities for separated categories |
| `immediate_departure_20261123/link_sensitivity` | Probit/cloglog alternatives, paired comparisons and whole-wallet cross-validation |
| `holding_zero_overnight_20261123` | Accounting/exclusion immediate fits, joint departure predictions and Table B.2 source collectors |
| `reviewer_tasks_20261106/t03_allocation/corrected` | Corrected accounting engine used for baseline and complete-rule sensitivity reconstructions |

Historical identifiers remain in directory names and output schemas to make the
executed inputs traceable. Only the accepted immediate `model_v2` is included;
the superseded model is omitted. No relay, authentication or deployment scripts
are included. No script in this lane deletes raw or scratch data.

## Roots and inputs

Set these roots in the process environment; no machine-specific default is used:

| Variable | Meaning |
|---|---|
| `STABLECOIN_CODE_ROOT` | Root of this release |
| `STABLECOIN_HOLDING_CODE_ROOT` | Optional override for this `analysis/holding` directory |
| `STABLECOIN_DATA_ROOT` | External working tree corresponding to `graph/most_active_wallets`, including stage inputs/results |
| `STABLECOIN_REFERENCE_ROOT` | External legacy `frequentist_condRE_gamma_tokenfix` tree containing the frozen role map |
| `STABLECOIN_ARCHIVE_ROOT` | External historical comparison files, pin manifests and compact exports; see `INPUTS.json` |
| `STABLECOIN_OUTPUT_ROOT` | New output tree, passed explicitly to workers |
| `STABLECOIN_SCRATCH_ROOT` | Root for bulky pieces and reconstruction diagnostics |
| `DUCK_TMP` | Stage-specific DuckDB spill directory |

The parameterized scripts keep their original relative data-tree names. Some
recovery/audit scripts intentionally write a named stage below `DATA_ROOT`;
use a fresh external working copy when replaying those steps. `INPUTS.json`
records the external input contracts without distributing their contents.
`make_input_manifests.py` writes the three CSV pin manifests from that metadata
after verifying that every supplied input has its recorded MD5. It never
changes a checksum to accept a different file.

The corrected source events, opening inventory, roles, old aggregate tables and
reference fits are required before the primary preparation stage. It verifies
the complete 642-wallet roster, all 500 previous wallet multiplicities, the old
fit and the archived transaction-first point estimate. Its four reference CSVs
must be supplied at `ARCHIVE_ROOT/transaction_fifo_20261123/baseline/reference/`.
These comparison artifacts are a remaining clean-reproduction dependency.

## Ordered commands

Commands below are local CLI forms. Run empirical reconstruction and refitting
through an appropriately resourced batch scheduler, not a cluster login node.
All output directories must be new. `H` denotes this lane directory; `O` denotes
`STABLECOIN_OUTPUT_ROOT`. The scripts stop if required predecessors or gates fail.

```sh
# Accepted positive-duration baseline, after corrected aggregates exist.
Rscript "$H/transaction_fifo_20261123/baseline/prepare.R" "$O/positive"
Rscript "$H/transaction_fifo_20261123/baseline/worker.R" "$O/positive" pilot
Rscript "$H/transaction_fifo_20261123/baseline/worker.R" "$O/positive" 1 500
Rscript "$H/transaction_fifo_20261123/baseline/merge.R" "$O/positive"

# Detailed reconstruction: run CHUNK=1 first, inspect it, then 2 through 24.
Rscript "$H/transaction_fifo_20261123/supplemental/reconstruct.R" CHUNK "$O/pieces" "$O/tmp"
Rscript "$H/transaction_fifo_20261123/sql_alias_compat_v2.R" aggregate "$H/transaction_fifo_20261123/supplemental" "$O/pieces" "$O/bins" "$O/tmp/aggregate"
```

The real-data reconstruction exposed tiny floating-point fragment differences.
`diagnose_bins.R`, `diagnose_reconstructed_stats.R` and
`finalize_equivalent_bins.R` preserve the independent moment/fit comparisons;
`extend_supplemental_cells_v2.R` appends covariate rows for tiny regenerated
cells without adding parameters or discarding their dollars. These are
**historical recovery stages with exact archived artifact gates**. They are not
generic automatic acceptance procedures for a new extract. After those gates
are satisfied, the accepted supplemental primary view supplies the following:

```sh
Rscript "$H/transaction_fifo_20261123/supplemental/prepare.R" PRIMARY_VIEW "$O/bins" "$O/supplemental"
Rscript "$H/transaction_fifo_20261123/supplemental/worker.R" "$O/supplemental" pilot 1 3 "$O/duration_runs"
Rscript "$H/transaction_fifo_20261123/supplemental/worker.R" "$O/supplemental" family 1 2000 "$O/duration_runs"
Rscript "$H/transaction_fifo_20261123/supplemental/worker.R" "$O/supplemental" deletion 1 500 "$O/duration_runs"
Rscript "$H/transaction_fifo_20261123/supplemental/merge.R" "$O/supplemental" family "$O/duration_runs" "$O/family_merged"
Rscript "$H/transaction_fifo_20261123/supplemental/merge.R" "$O/supplemental" deletion "$O/duration_runs" "$O/deletion_merged"
Rscript "$H/transaction_fifo_20261123/sql_alias_compat_v2.R" curves "$H/transaction_fifo_20261123/supplemental" "$O/supplemental" "$O/curves"

# Full zero/nonzero receipt-cell aggregation, then both accounting models.
Rscript "$H/immediate_departure_20261123/aggregation/aggregate_v2.R" "$O/zero_cells"
Rscript "$H/immediate_departure_20261123/model_v2/worker.R" prepare MODEL_INPUT_CSV "$O/immediate"
Rscript "$H/immediate_departure_20261123/model_v2/worker.R" point "$O/immediate" OLDER_TX
Rscript "$H/immediate_departure_20261123/model_v2/worker.R" bootstrap "$O/immediate" OLDER_TX 1 500
Rscript "$H/immediate_departure_20261123/model_v2/worker.R" merge "$O/immediate" OLDER_TX
# Repeat point/bootstrap/merge with FIFO_BASE for the former block-priority rule.
```

`MODEL_INPUT_CSV` has columns `name,path,md5`, with one `aggregation_prepared`
row pointing to the newly aggregated `prepared.rds`. Its contents are external.
Link sensitivity uses `worker.R prepare BASE OUT`, followed by `point OUT RULE
LINK`, `bootstrap OUT RULE LINK FIRST LAST`, `merge OUT RULE`, `cv OUT RULE LINK
FOLD`, and `cv_merge OUT`. `RULE` is `OLDER_TX` or `FIFO_BASE`; `LINK` is `logit`,
`probit`, or `cloglog`. Preparation retains the executed exact baseline-state
gate: a newly serialized prepared RDS is not automatically accepted as equivalent.

Table B.2 accounting/exclusion fits use `prepare_accounting_v3.R OUT`, then
`exclusions.R PREP pilot 1 500 OUT`, `exclusions.R PREP bootstrap 1 500 OUT`, and
`exclusions.R PREP merge 1 500 OUT`. Inspect the pilot before production.
`joint.R` and `joint_fifo_families.R` combine the fitted immediate probability
and positive-duration CDF at each covariate setting before dollar averaging.
They are not products of independently averaged component predictions.

## Statistical settings retained

- The primary positive and immediate fits retain 500 complete-wallet draws
  within category, seed `20260908 + draw`. A category with no immediate dollars
  in one prescribed draw has an exact boundary probability; no draw is dropped.
- Immediate standardized probabilities use a common received-dollar token/week
  mix, resampled with each draw. Each outcome has its own simultaneous
  15-category-pair family. Positive-duration bridge comparisons subtract the
  bridge coefficient within each draw; exponentiation gives median ratios.
- Duration-family sensitivity uses 2,000 paired draws, seed `20261104 + draw`,
  and common 2% time bins for family likelihood comparisons. Its 25-quantity
  equivalence family retains the original unidentified reference, not bridges.
- Targeted deletions fix the largest three DeFi and two bridge wallets using
  positive-duration dollars. Their paired draws put target multiplicities at
  one before deletion and zero after. Top-five recipients use all inflow.
- `FIFO_BASE`, `LIFO_S1`, and `PROP_S1` retain same-block priority. `OLDER`
  prioritizes older inventory. They are complete-rule alternatives; LIFO and
  proportional are **not** transaction-first variants. No unexecuted new
  transaction-first LIFO/proportional results are included.

## Display output contracts

`DISPLAY_MAP.json` links current figures/tables to the producers in this lane.
Table B.2's inputs are `table4_positive_duration.csv`,
`accounting_v3/zero_robustness_points.csv`, and the primary link sensitivity's
`standardized_probabilities.csv`. The positive output is still coded relative
to unidentified; presentation subtracts `beta_Bridge` for each category.
The main category table additionally uses `same_block_fitted.json` and
`holding_time.json`. `figures/assemble_category_results.py` combines these with
the weekly total-flow and balanced-probability compact exports, using the
unchanged separate-outcome 15-pair inference kernel.

## Checks and remaining work

Run `python check_sources.py --rscript Rscript --output CHECK_DIR`, optionally
with `--r-library PATH` for an existing dependency library. It copies the source
lane to a temporary directory, parses all sources, and runs synthetic objective,
gradient, boundary, FIFO-oracle, fitting, pairing and orchestration checks.
It does not use the empirical sample or rerun its bootstrap. Required R packages
include `jsonlite`, `lpSolve`, `survival`, `DBI`, `duckdb` and `data.table`;
Python inference uses NumPy and SciPy. Dependencies are not bundled.

Before claiming a clean reproduction, supply/rebuild the external prepared
states and comparison artifacts, replace historical recovery dependencies with
an independently validated fresh-input workflow, restore a tested environment,
and verify all resulting tables/figures. The source and statistical gates are
preserved so those gaps remain visible rather than being silently bypassed.
