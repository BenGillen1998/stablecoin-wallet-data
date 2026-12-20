# Figures and tables

Use [render_from_deposit.py](../render_from_deposit.py) and
[tables_from_deposit.py](../tables_from_deposit.py) for the current eight
figures and six tables. The [code guide](../README.md) gives the commands.

The instructions below apply to the **original research exports** as of
December 10, 2026. Run them from `code/`. The historical table exporter
includes an earlier Table B.3 and labels the contract list C.1. The public
exporter follows the current supplement numbering (S1.1) and omits B.3.
Table 3 reports the category comparisons. Figure 8 shows total-flow ratios
and fixed-flow mean-imbalance differences.

`src/figure1-option-l-page-2.pdf` is original schematic source artwork, and
`src/wallet_example.py` contains the hypothetical accounting example, not data.

## Render figures

Use Python with `matplotlib`, `numpy` and `pymupdf`. Table emission and adapter
construction also use `pandas`. The retained plotting sources are unchanged;
`render.py` supplies their inputs and output paths explicitly.

```sh
python figures/render.py --inputs /path/to/figure-inputs.json --output /path/to/figures
```

The input JSON maps the keys below to paths. Absolute paths are accepted;
relative paths are resolved against `--data-root` or `STABLECOIN_DATA_ROOT`.
Without a map, the default for key `name` is
`STABLECOIN_DATA_ROOT/figure_inputs/name.csv`. `inputs.example.json` shows this
layout. `--figures 1 6` renders only the two wholly schematic figures and needs
no external inputs. `--output` may also be supplied as
`STABLECOIN_OUTPUT_ROOT`. Output files are named exactly as in the current paper.

| Figure | Input-map keys | Numerical producer |
|---|---|---|
| 1: monetary functions | None | Schematic source artwork |
| 2: weekly and holding observations | `near_offsetting_by_gross_flow`, `imbalance_histogram`, `duration_histogram_log10`, `same_block_share_by_arrival_month` | Weekly `exports/export_numeric.py`; holding transaction-first `supplemental/curves.R` |
| 3: pooled and total-flow-ranked imbalance | `imbalance_bins`, `weekly-imbalance-by-flow-rank` | Weekly `exports/descriptive_exports.py` |
| 4: composition and inflow | `category-counts`, `composition-role-timing` | `prepare_inputs.py`, below |
| 5: weekly category time series | `weekly-observed` | Weekly `exports/descriptive_exports.py` |
| 6: holding reconstruction | None | `src/wallet_example.py`, transaction-first FIFO worked example |
| 7: category departure times | `role-timing` | Holding transaction-first `supplemental/curves.R` |
| 8: event results | `event-means`, `event-flows` | Weekly `event_family6/recalculate.py`; `prepare_inputs.py` from weekly `events/event_merge.R` outputs |

The weekly exporters write to `STABLECOIN_OUTPUT_ROOT/weekly/descriptive` and
`.../weekly/readiness`. The event-family-six exporter writes to
`.../weekly/event-family6`. Other run paths are controlled by the lane-specific
commands; consult `analysis/weekly/README.md` and `analysis/holding/README.md`.
Point the map directly to these output files; copying them into one directory
is optional.

The schematic endpoint heights in Figure 2 are illustrative. Its small activity
diagram retains the fixed sample counts used in the paper. Figure 3 uses raw
post-filter imbalance with no epsilon recoding and twenty equal-count flow
bins. Figure 5 omits the discontinued direction outcome. Figure 7 is descriptive,
not a model prediction. Figure 8 rejects the obsolete twelve-contrast input:
its imbalance intervals cover six fixed-flow events using all 5,000 draws.
Its total-flow intervals retain the separate 24-coefficient, 500-draw family.

## Build three small display adapters

```sh
python figures/prepare_inputs.py \
  --raw-panel /path/to/descriptive_raw_panel.csv \
  --holding-role-timing /path/to/curves/role-timing.csv \
  --event-coefficients /path/to/event_coefficient_intervals.csv \
  --output /path/to/display-adapters
```

This writes `category-counts.csv`, `composition-role-timing.csv`, and
`event-flows.csv`. Counts use unique addresses in the raw weekly panel; inflow
shares use the current holding reconstruction's category inflow sums. Event
flow changes are `100 * (exp(coefficient) - 1)` and retain the original interval
family. The renderer converts those changes to ratios for the current Figure 8.
These adapters were checked against the current paper without using the older
transcribed composition data. They do not fit or refit a model.

## Emit table values

First assemble the four accepted compact model exports for Table 3:

```sh
python figures/assemble_category_results.py \
  --total-flow /path/to/total_flow.json \
  --balanced-probability /path/to/balanced_probability.json \
  --same-block /path/to/model_v2/OLDER_TX/results/same_block_fitted.json \
  --holding-time /path/to/holding_export/holding_time.json \
  --output /path/to/category-comparisons
```

The unchanged total-flow JSON comes from the reference weekly-model export.
The balanced JSON is written by weekly `exports/balanced_comparisons.py`.
Immediate and positive-duration JSONs are written by the corresponding accepted
holding mergers. This adapter uses the unchanged weekly `inference.py` kernel,
checks the prescribed 500 sample IDs, the transaction-first accounting rule,
and the modeled immediate estimand. It emits all 60 pairwise rows and the 20
bridge rows, without making a joint cross-outcome test. The fitting/merging
stages' acceptance and provenance checks remain necessary; compact inputs alone
do not certify new model fits.

```sh
python figures/tables.py --inputs /path/to/table-inputs.json --output /path/to/tables
```

Use `--tables 3 B2` for a subset. `table-inputs.example.json` names each required
input. Outputs are `table_<number>.tex` tabular contents and `table_values.json`
with formatted cells, input hashes and estimand notes. They reproduce numerical
content; captions and publication layout remain author-controlled in the TeX
manuscript. The emitted tabular content requires `booktabs` and math support.

| Table | Input-map keys | Producer / definition |
|---|---|---|
| 1: weekly summaries | `raw-panel` | Current weekly raw panel; denominators change from all weeks to active weeks to stablecoin-active weeks |
| 2: observed holding summaries | `wallet-holding-summary`, `holding-months` | Transaction-first `curves.R`; all recorded inflow denominator, immediate amounts, observed horizons and unmatched stock |
| 3: bridge comparisons | `pairwise-comparisons` | Combined raw-imbalance / transaction-first comparison report; all 60 pairwise rows are validated before selecting the five bridge comparisons per outcome |
| B.1: weekly robustness | `weekly-robustness` | Weekly `exports/export_numeric.py` -> `table3_raw.csv`; former epsilon-recoding row is omitted |
| B.2: holding robustness | `holding-positive`, `holding-immediate`, `holding-link-probabilities` | Holding `assemble_table4.py`, `prepare_accounting_v3.R`, immediate link worker |
| B.3: imbalance fit and prediction | `raw-panel`, `weekly-calibration`, `weekly-cv` | `family/conditional_calibration.csv`; `cv_extended_merged_v2/scores.csv`, raw encoding and whole-wallet folds |
| C.1: token contracts | `token-config` | Package `config/token_scale_conventions.csv`, including both historical contracts |

Table 3 preserves the original simultaneous inference over all fifteen category
pairs separately for each outcome, with all 500 draws. Selecting bridges does
not recalculate smaller-family intervals. Ratio estimates and intervals use two
significant digits; probability differences use one decimal place. Stars use
the existing adjusted p-values. Table B.2 gives five immediate probability
differences from bridges (percentage points), then five log-duration coefficient
differences from bridges. These sensitivity entries are point estimates. LIFO
and proportional rows retain the existing block-priority runs; they are not
unrun transaction-first variants. Alternative immediate links reuse the positive
component; alternative positive-duration families reuse the immediate component.

The fitted `All` column of B.1 is the baseline-category-frequency weighted
average of standardized category probabilities. B.3 calibration instead uses
actual categories and fitted random intercepts; these quantities are not
interchangeable. B.3 predictive scores are separate held-out calculations.

## Checks and limits

Run the data-free display checks with

```sh
python figures/check_sources.py
```

These check sample denominators on a small synthetic panel, number formatting,
conservation in the hypothetical accounting example, and rejection of the
obsolete event family or a recoded panel. They do not reproduce empirical fits.

Some upstream lanes still require external archived comparison inputs or a
research-layout archive. The input maps make those requirements explicit;
missing inputs cause an error rather than silently substituting an older fit.
No results for the unrun transaction-first LIFO/proportional variants are
invented. Full-production reproduction and clean-environment certification are
separate package-level checks.
