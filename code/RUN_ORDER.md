# Original research workflow

For the shorter workflow using only the public CSVs, start with the
[code guide](README.md). All paths below are relative to `code/`.

Read `DATA_ACCESS.md` before running anything on the full records. Synthetic
checks can be run without those records. The historical names `A`, `M`, and
`I` in code do not always match the paper's notation: use each producer's
documented schema, not a name-based guess.

## 1. Acquisition and corrected input construction

Use `sql/` and `analysis/data/README.md`. The correction chain restores genuine
repeated transfers and the two historical stablecoin contracts. It produces a
corrected panel and corrected holding-event records. Alternative datasets are
rebuilt using the corrected ranking inputs.

The historical panel and cohort scripts retain recoding as an intermediate
validation step. Their recoded imbalance column is not the current outcome.
Run the raw-imbalance preparation in the weekly lane before any final weekly
summaries or fits. The one-dollar filter, roster, weeks, covariates and spline
design remain fixed as specified in the analysis.

## 2. Activity and total flow

The retained activity/asset-use and total-flow model sources are in
`analysis/data/reference_models/`. They use the corrected panel and provide
the unchanged components of the paper's weekly model. Refer to the data README
for the distinction between fitting only A1/A2 and reconstructing their
historical paired bootstrap archive.

## 3. Weekly imbalance, comparisons and events

Follow `analysis/weekly/README.md` for preparation, fine-grid baseline endpoint
fits, Gaussian interior, retained wallet bootstrap, family sensitivities,
prediction, and held-out checks. Run point stages before their bootstrap or
prediction stages. No inference should silently drop failed draws or combine
independently generated resamples as paired.

The current event exporter uses the six **fixed-flow** contrasts. Its
two-sided Bonferroni limits use tail probability `0.025/6`. The total-flow
panel uses the separate 24-coefficient simultaneous adjustment; do not replace
it with an unadjusted ratio interval or the discarded direction family.

## 4. Holding reconstruction and two-part model

Follow `analysis/holding/README.md`. Same-transaction matching precedes FIFO
allocation. Receipt amounts assigned to immediate departure and positive
duration are modeled separately, including censoring for the positive part.
The immediate model and positive-duration model use matching category/token/
arrival-week settings for interpretation; their coefficient scales differ.

Preserve each sensitivity's accounting rule and exclusion population. In
particular, LIFO/proportional rows in the present paper are block-priority
checks, whereas the primary rule is transaction-first. Alternative links leave
the positive-duration fit unchanged; alternative duration families leave the
immediate component unchanged.

## 5. Tables and figures

Follow [the display guide](figures/README.md) to supply the original inputs.
The repository also provides a shorter path using the released CSVs.
Bridge comparisons must be derived from the paired
category differences and their simultaneous inference, not by subtracting
confidence interval endpoints. Table B.2 uses five immediate-departure
differences followed by five positive-duration coefficient differences.

## 6. Validation

Run `python tools/verify_package.py` and the [synthetic checks](README.md#source-checks).
The checks verify the code snapshot and selected numerical routines.
A full replay requires the [external inputs](DATA_ACCESS.md).
