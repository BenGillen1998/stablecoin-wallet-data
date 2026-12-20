# Data construction and retained flow models

These sources build the inputs used by the current weekly and holding analyses.
The `legacy_core` directory supplies the upstream extraction and roster stages;
it is not the current imbalance or holding-time estimator. Historical column
names and numerical guards are retained. In the manuscript, total flow is
inflow plus outflow and imbalance is their absolute difference divided by total
flow.

## Order

1. Export the public records with the queries in `sql/` and follow
   `DATA_ACCESS.md`. Run the deduplication, native-Ether ranking, weekly-price,
   labeling and panel-construction sources in `legacy_core/`. Their headers
   specify inputs and outputs. The original panel's observation periods and
   one-dollar transfer filter are retained by the subsequent corrections.
2. From `corrections/`, run `t04_gfactor.R`, `t04_legacy.R`,
   `t04_gfix_build.R`, `t04_weekly_gfix.R`, then `t04_panel_v2.R`.
   These restore repeated genuine transfers and the historical TUSD/sUSD
   contracts. The first stage requires the earlier event and opening-inventory
   objects as well as its recorded diagnostic input files. These requirements
   have not been silently removed.
3. The resulting corrected panel has recorded MD5
   `236ea13b4c61f2e79a12fbdc7f5b6a11`. **It is an intermediate panel with the old
   recoding retained for validation.** Apply `analysis/weekly/`'s raw-imbalance
   preparation before fitting or describing the current imbalance results.
   Its final panel has recorded MD5 `45efb2c76525f20abf0effaa396102c9`.
4. `cohorts/` rebuilds the uncorrected comparison rosters used as guards and
   then the corrected alternative datasets (`p1_stage`, `p1_rank`,
   `p1_weekly`, `p1_strata`). Its plan describes the original construction;
   the current raw-imbalance collector in `analysis/weekly/` replaces the
   recoded outcome. Do not use the intermediate recoded shares as the paper's
   final values. Reference CSVs read through `REFS_JSON` remain external.
5. `reference_models/` contains the executed source for the retained activity,
   asset-use and total-flow estimates and their wallet-bootstrap draws. The
   point fitter supports `FITS=A1,A2` for those two blocks. The historical
   bootstrap requires all four historical slots, so its reference fits and
   bootstrap preparation use `FITS=A1,A2,A3,A4`; only A1/A2 are retained in the
   current paper. Current imbalance inference comes from `analysis/weekly/`.
   No direction result is presented in the manuscript.

## Running an individual stage

Run scripts with their containing directory as the working directory. For a
reviewable command, the package includes an environment-file runner:

```sh
python tools/run_data_stage.py --list
python tools/run_data_stage.py corrections/t04_panel_v2.R --config my-inputs.json
python tools/run_data_stage.py corrections/t04_panel_v2.R --config my-inputs.json --execute
```

The default is a dry run. `my-inputs.json` is a JSON object mapping the R
script's environment variable names to explicit paths or settings, for example
`{"PANEL":"/data/previous-panel.rds","OUT_DIR":"/outputs/corrected-panel"}`.
Supply **all** inputs listed in the script header; this abbreviated example
does not constitute a full configuration. The runner checks literal required
variables and existing input paths before execution. It does not submit jobs,
download data, change scientific guards, or infer a dependency that is missing.

Activity/total-flow point fits can be requested as follows (set `HIER_PANEL`
and `OUT_DIR_A` in the environment file):

```sh
python tools/run_data_stage.py reference_models/hier_fit.R --config flow-inputs.json --execute
```

For the original wallet bootstrap set `BOOT_MODE=case`, `BOOT_SEED=20260915`,
`BOOT_B=510`, `BOOT_CENTRE=full` and `BOOT_EVENTS=1`. The runner supplies these
defaults for `reference_models/hier_boot_chunk.R`. Use prescribed IDs 1--510;
retain 1--500 excluding 26, 99, 179, 210, 319, 352, 371, 400, 433 and 442, plus
501--510. The original event fits are required for that historical archive;
current imbalance event fits are separately produced in the weekly lane.
Never change centering or the replacement rule merely to get a desired result.

## Exact-replay boundary

This directory preserves the executed staged pipeline, including checks against
older constructed inputs. A clean rebuild of all those dependencies from the
public exports has **not** been validated in this package. In particular,
frozen scaling/model metadata, original ranking objects, and intermediate
comparison files are not included. Some RDS hashes depend on serialization
and embedded provenance as well as values. A value-equivalent fresh object
must be independently validated before a recorded pin can be changed.

The 22-row `config/token_scale_conventions.csv` is the current complete
contract list: 19 stablecoins, two historical contract addresses and WETH.
The upstream legacy scripts use the original 20-contract core; the correction
stage adds the two historical contracts explicitly. Do not add them twice.
