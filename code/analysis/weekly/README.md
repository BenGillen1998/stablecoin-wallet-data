# Weekly flow models and checks

This lane contains the executed sources for the adopted **raw imbalance**
analysis. It retains the one-dollar transfer filter and the fixed selected
wallets, observation periods, predictors, spline bases and centering. The
response is the post-filter absolute net-flow / total-flow ratio. Exact zeros
and ones remain endpoints; tiny positive values enter the interior without
epsilon recoding. Direction is not a reported outcome or an additional fitting
stage in this lane.

The sources derive from `no_epsilon_rerun_20261123`, with the December 7
six-event interval exporter. The package changes path resolution and refreshes
source-integrity pins for those path changes; input checks, statistical formulas,
optimization acceptance rules, draws and numerical tolerances are retained.
The public code manifest records the distributed hashes. Vendored
libraries are intentionally kept with the fitting branches that pin them.

## What can be run

* `baseline/` fits the three-part logit-normal imbalance model with fine-grid
  endpoint integration and an analytic Gaussian-interior integral. The 500
  wallet-bootstrap fits recompute all three components and standardized
  category probabilities.
* `events/` fits the primary logit-normal event analysis with Laplace endpoint
  fits and the same fitted total-flow coefficients, after exact row and design
  checks. It retains every one of 5,000 prescribed draws. Its original merger
  also exports archived flow-adjusted contrasts; **the current paper uses the
  fixed-flow contrasts only**, summarized by `event_family6/` below.
* `checks/` contains the observed dataset/threshold checks, alternative-family
  points, ordered-beta bootstrap and original logit-normal/ordered-beta
  cross-validation. `checks_merge/` verifies complete draw/fold collections.
* `cv_extended/` adds beta and Gamma interiors on the identical held-out rows.
  `merge_v2.R` is the accepted merger. It preserves the original comparisons
  with archived recoded fits as reproduction checks, but the paper's current
  results use its `encoding=raw` rows.
* `supplemental_more/` contains the paired alternative-family fits and the
  known-entity resampling check. `family_standardized/` combines accepted
  interiors with the baseline fine-grid endpoints. `supplemental_aggregation/`
  checks daily and token aggregation. `supplemental_numeric/` checks likelihood
  integration. These directories do not contain uncompleted beta/Gamma event
  extensions.
* `exports/` and `event_family6/` turn retained outputs into the current
  numerical displays. These use no refitting. The parent `figures/` lane
  prepares the actual figure/table files.

The activity/asset-use and total-flow models are unchanged by removing
imbalance recoding. Their fitting and bootstrap sources are in the parent
package's `analysis/data/reference_models` lane; no redundant refit is implied by
this weekly lane.

## External input directories

The original workflow below expects research objects in external directories.
Use the [code guide](../../README.md) for scripts that work directly from the
public weekly CSVs.

| Variable | Expected contents |
|---|---|
| `STABLECOIN_DATA_ROOT` | Research data/results tree corresponding to `graph/most_active_wallets`; includes `reviewer_20261106/tc/three_part/point_LN.rds`, original direct draw files, and `no_epsilon_rerun_20261123/` |
| `STABLECOIN_REFERENCE_ROOT` | Reference tree corresponding to `frequentist_condRE_gamma_tokenfix`, including the corrected original weekly panel |
| `STABLECOIN_ARCHIVE_ROOT` | `jobs/` contains selected historical fitting references by their relative job-folder names; `research/` contains repository-shaped archived compact inputs and structural figure templates |
| `STABLECOIN_RESEARCH_ROOT` | Optional override for the preceding `research/` directory, useful when validating an existing local research checkout |
| `STABLECOIN_OUTPUT_ROOT` | New results; exporters write only below `weekly/` here |
| `RSCRIPT` | Optional Rscript executable for the independent event-summary verification; default `Rscript` on PATH |

`NOEPS_PANEL`, `NOEPS_OLD_PANEL`, `NOEPS_LIB`, `NOEPS_METADATA`,
`NOEPS_CERTIFIED_POINT`, `NOEPS_CERTIFIED_OB` and `BASELINE_DIRECT_REPS` retain
their original explicit overrides. `NOEPS_LIB` defaults to the included
`baseline/vendor` directory. `NOEPS_DESCRIPTIVE_CSV` can override the raw-panel
CSV used by the exporters. The scripts read the data/reference/archive roots;
they do not populate them automatically or authenticate to a computing service.

Required frozen input objects include:

| Input | Recorded MD5 | Reason |
|---|---|---|
| Original corrected full `hier_panel.rds` | `236ea13b4c61f2e79a12fbdc7f5b6a11` | Fixed rows, selected wallets and unaffected predictor columns |
| Frozen `point_LN.rds` metadata | `d743c0e140d538fa585a79716b5efb39` | Predictor bases, centering, event design and unchanged flow fits |
| Prepared raw-response panel | `45efb2c76525f20abf0effaa396102c9` | Canonical serialized input for supporting checks |
| Earlier raw-response family point | `52a59e8a3630e8062b9bc748e5639872` | Independent reproduction target used by family checks |
| Refined ordered-beta point | `11bd7258add8a05722df26a6fdb54aed` | Accepted ordered-beta point used by family checks |

The exact original sample-row files are also required by the fit workers. They
are checked, rather than replaced by an unverified new draw stream. Recreating
the same numerical panel with different R serialization or provenance
attributes can change its hash; do not disable the checks to bypass this.

## Fitting and summary commands

Use R with `glmmTMB`, `TMB`, `Rcpp`, `Matrix` and the packages listed in the
parent environment instructions. Fine-grid fitting needs a working C++ toolchain.
Set numerical-library thread counts to one per fitting worker. Run empirical
fits within appropriate compute allocations, not on a cluster login node.
The examples below use shell variables for explicit external paths.

```sh
# Preparation and a descriptive export; the original corrected input is required.
Rscript analysis/weekly/prepare_inputs.R "$ORIGINAL_PANEL" "$NEW_PANEL_DIR"
Rscript analysis/weekly/export_descriptive_panel.R "$ORIGINAL_PANEL" "$DESCRIPTIVE_CSV"

# inputs.csv columns: name,path,md5; mandatory names original_panel and metadata.
# Optional prepared_panel and previous_noepsilon rows retain their original gates.
Rscript analysis/weekly/baseline/baseline_worker.R point "$INPUT_MANIFEST" "$BASELINE_OUT"
Rscript analysis/weekly/baseline/baseline_worker.R pilot "$INPUT_MANIFEST" "$BASELINE_OUT"
Rscript analysis/weekly/baseline/baseline_worker.R array "$INPUT_MANIFEST" "$BASELINE_OUT" 1 50
# Run each task index 1,...,50, then:
Rscript analysis/weekly/baseline/baseline_merge.R "$INPUT_MANIFEST" "$BASELINE_OUT"

Rscript analysis/weekly/events/event_point.R "$RAW_PANEL" "$ORIGINAL_PANEL" "$METADATA" "$EVENT_OUT" "$RAW_PANEL_MD5"
Rscript analysis/weekly/events/event_worker.R "$RAW_PANEL" "$ORIGINAL_PANEL" "$METADATA" "$DIRECT_REPS" "$EVENT_OUT" "$RAW_PANEL_MD5" 1:5000 1
Rscript analysis/weekly/events/event_merge.R "$EVENT_OUT"

Rscript analysis/weekly/checks/family_points.R "$FAMILY_OUT"
Rscript analysis/weekly/checks/observed_datasets.R "$FROZEN_COHORT_MANIFEST" "$OBSERVED_OUT"
Rscript analysis/weekly/checks/cv_worker.R wallet 1 "$CV_WALLET_1_OUT"
Rscript analysis/weekly/checks/cv_worker.R block 1 "$CV_BLOCK_1_OUT"
# Repeat each CV scheme for folds 1,...,5.
Rscript analysis/weekly/checks/ob_bootstrap.R "$DIRECT_REPS" "$OB_OUT" 1 50
```

Headers of the additional workers give their positional arguments. Their
preflight/pilot gates and input manifests must be satisfied before production.
All output roots should be new. Source hashes change when paths are made
portable: fitted objects produced by the former source versions must not be
silently presented as outputs of the new source version. Compact numeric
exporters below are the direct route for verifying retained published results.

```sh
python analysis/weekly/exports/balanced_comparisons.py --baseline-merged "$BASELINE_MERGED" --out "$PAIRWISE_OUT"
python analysis/weekly/exports/descriptive_exports.py
python analysis/weekly/exports/export_numeric.py
python analysis/weekly/event_family6/recalculate.py
```

The descriptive and numeric exporters require the archived structural templates
and compact outputs at their documented repository-relative names. They write
`weekly/descriptive`, `weekly/readiness` and `weekly/event-family6` beneath
`STABLECOIN_OUTPUT_ROOT`. The obsolete recoding sensitivity row is omitted from
the current Table B.1 export. No raw draws or table/figure input data are bundled.

## Inference and current-paper mapping

The baseline retains IDs 1–500 excluding 26, 99, 179, 210, 319, 352, 371, 400,
433 and 442, plus 501–510. Seeds are `20260915 + ID`; no new imbalance failures
were dropped or replaced. Baseline worker pilot IDs are 1, 113, 333 and 374.
The event analysis uses every ID 1–5000 with the same seed formula.

| Paper display or claim | Numerical source |
|---|---|
| Table 1; Figures 3 and 5 | Raw descriptive panel and `exports/`; observed shares/counts |
| Table 3 balanced-probability differences | `baseline/merged/standardized_point.csv` and `standardized_draws.csv`, then `exports/balanced_comparisons.py`; current intervals cover all 15 pairs separately for this outcome |
| Figure 8 total-flow panel | `events/event_coefficient_intervals.csv`; 500 retained draws and the separate 24-coefficient simultaneous family |
| Figure 8 imbalance panel | `event_family6/recalculate.py`; 5,000 draws, type-7 percentile limits at `0.025/6` and `1-0.025/6` |
| Table B.1 observed and fitted rows | `checks/observed_datasets.R`, `family_points.R`, and `exports/export_numeric.py` |
| Table B.3; score comparisons | `family/conditional_calibration.csv` and accepted `cv_extended/merge_v2.R` outputs, raw rows only |
| Distribution robustness of category comparisons | `supplemental_more/family_worker.R` and `family_standardized/` with common fine-grid endpoints |
| Temporal/token aggregation; known-entity check | `supplemental_aggregation/` and `supplemental_more/dependence_*` |

The baseline merger's older ten-contrast mean/balance bands remain diagnostic
outputs; they are not the all-15-pair bands displayed in current Table 3. The
pairwise exporter uses centered bootstrap sup-t bands, order 476 of 500 maxima,
and matched plus-one adjusted p-values. Bridge comparisons are a subset of this
15-pair family. Different outcomes and event-panel families are not jointly
covered. CV score differences use 2,000 paired wallet resamples with fixed
folds and fits, seed 20261106, and exploratory pointwise percentile intervals.

## Verification and remaining reproduction boundary

Packaged checks include `events/test_event_predictions.R`,
`cv_extended/test_core.R`, `family_standardized/test_core.R` and
`baseline/test_endpoint.R`. The latter is a small synthetic fine-grid fit, not
an empirical refit. Some other historically named test scripts require the
external frozen panel or archived reference results; their headers identify
those inputs.

During packaging, source parsing and synthetic mathematical checks were run.
The descriptive exports, current balanced-pairwise inference and six-event
intervals were also recomputed from retained local inputs. Independent base R
verified the event endpoints to numerical precision. These checks validate
packaging and arithmetic; they do not constitute a new full-sample model
bootstrap or a clean environment restore.

The public-extract-to-final-model pipeline is not yet turnkey. Frozen metadata,
original sample-row archives, accepted comparison objects and some historical
shape templates are external prerequisites not recreated by this lane. Those
gates remain explicit. A later end-to-end reproduction must either reconstruct
them under the existing checks or establish and independently validate new
equivalent checks; this package does not silently replace them.
