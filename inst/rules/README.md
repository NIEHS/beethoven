# Pipeline rules

[Back to the project README](../../README.md)

The root [Snakefile](../../Snakefile) loads these rule files and [config/config.yaml](../../config/config.yaml). Each script rule dispatches an R script from `inst/scripts/` through the named `beethoven` Conda environment. Paths below are relative to the repository root.

See the [script guide](../scripts/README.md) for processing details, the [output guide](../../output/README.md) for artifact conventions, and the [configuration guide](../../config/README.md) for runtime resources.

## Rule files

| File | Purpose |
| --- | --- |
| [a01_initiate.smk](a01_initiate.smk) | Initialize calendar and shared time batches |
| [b01_download.smk](b01_download.smk) | Download hourly, daily, and static sources |
| [c01_calculate.smk](c01_calculate.smk) | Calculate monitoring-site covariates |
| [d01_model.smk](d01_model.smk) | Spatial CV and Spark models |
| [e01_grid.smk](e01_grid.smk) | Prepare grid and covariates |
| [f01_predict.smk](f01_predict.smk) | Predict with base and meta learners |
| [g01_plot.smk](g01_plot.smk) | Plot OOF evaluation, maps, and time series |

## Rule naming

Use `prepare_<domain>_<role>[_<source>]` for data-preparation rules, `prepare_<learner>_cv` for CV, `fit_<learner>` for fitting, `predict_grid_<learner>` for grid prediction, and `plot_<product>` for plotting. PNG filename stems and rule output keys use the `gg_` prefix.

Snakemake sections use labelled dashed comment separators padded to 88 characters.

## Rules and outputs

| Tier | Script prefix | Rules | Principal outputs |
| --- | --- | --- | --- |
| initiate | `a` | `initiate_calendar` | Dates, years, and date chunks under `output/init/`. |
| initiate | `a` | `initiate_batch` | Hourly index, named time batches, and UTC boundaries under `output/init/`. |
| download | `b` | `download_aqs`, `download_geos`, `download_hrrr`, `download_hms` | Download manifests under `output/download/`. |
| download | `b` | `download_gmted`, `download_koppengeiger`, `download_ecoregions`, `download_groads`, `download_population` | Static-source download manifests under `output/download/`. |
| train | `c` | `prepare_train_obs_aqs` | Monitoring locations under `output/train/sites/`, observation batches under `output/train/feat/aqs/`, and `db_train_obs_aqs_sptmpl.qs` under `output/train/feat/`. |
| train | `c` | `prepare_train_feat_geos`, `prepare_train_feat_hrrr`, `prepare_train_feat_hms` | Source covariates and path manifests under `output/train/feat/`. |
| train | `c` | `prepare_train_feat_gmted` | `output/train/feat/db_train_feat_gmted_sp.qs`, referencing the joined spatial data under `gmted/join/`. |
| train | `c` | `prepare_train_feat_koppengeiger`, `prepare_train_feat_ecoregions`, `prepare_train_feat_groads`, `prepare_train_feat_population` | One `db_train_feat_<source>_sp.parquet` file per source under `output/train/feat/`. |
| train | `c` | `prepare_train_feat_spacetime` | Derived hourly covariates under `output/train/feat/spacetime/` and their path manifest. |
| train | `c` | `prepare_train_feat` | `output/train/feat/db_train_feat_sptmpl.qs`, referencing `output/train/feat/merge/`. |
| model | `d` | `prepare_base_cv`, `prepare_meta_cv` | CV indices under `output/cv/{base,meta}/`; shared parameters under `output/cv/base/`. |
| model | `d` | `fit_base`, `fit_meta` | OOF predictions under `output/train/pred/{base,meta}/oof/`, models under `output/model/{base,meta}/`, and metrics under `output/eval/{base,meta}/`. |
| grid | `e` | `prepare_grid_sites` | Sampled CONUS H3 center points under `output/grid/sites/` and a manifest of site-time Parquet batches under `output/grid/index/`. |
| grid | `e` | `prepare_grid_feat_geos`, `prepare_grid_feat_hrrr`, `prepare_grid_feat_hms` | Source covariates and path manifests under `output/grid/feat/`. |
| grid | `e` | `prepare_grid_feat_gmted` | `output/grid/feat/db_grid_feat_gmted_sp.parquet`, containing the joined spatial data. |
| grid | `e` | `prepare_grid_feat_koppengeiger`, `prepare_grid_feat_ecoregions`, `prepare_grid_feat_groads`, `prepare_grid_feat_population` | One `db_grid_feat_<source>_sp.parquet` file per source under `output/grid/feat/`. |
| grid | `e` | `prepare_grid_feat_spacetime` | Derived hourly covariates under `output/grid/feat/spacetime/` and their path manifest. |
| grid | `e` | `prepare_grid_feat` | `output/grid/feat/db_grid_feat_sptmpl.qs`, referencing `output/grid/feat/merge/`. |
| predict | `f` | `predict_grid_base` | `output/grid/pred/base/mean/db_grid_pred_base_mean_sptmpl.qs`. |
| predict | `f` | `predict_grid_meta` | `output/grid/pred/meta/mean/db_grid_pred_meta_mean_sptmpl.qs`. |
| plot | `g` | `plot_evaluation` | Observed-versus-predicted OOF meta evaluation PNG under `output/plots/`. |
| plot | `g` | `plot_maps` | Ensemble and per-learner grid mean PNGs under `output/plots/`. |
| plot | `g` | `plot_timeseries` | Hourly ensemble time-series PNG under `output/plots/`. |

## Dependencies and file tracking

AQS preparation declares and reads all nine download manifests, so it waits for the four hourly/daily sources and all five static downloads before producing the training sites. Non-AQS download manifests are marked `ancient()` in this rule to ignore their timestamps as rerun triggers. Training covariate rules depend on the resulting sites; grid preparation follows meta-model fitting. Static download rules also depend on the initialized dates, although their scripts use fixed source selections.

The initialization rules provide the shared calendar and hourly batch definitions used across observations, grid indices, covariate extraction, and merging. See [calendar and batches](../scripts/README.md#calendar-and-batches) for their boundary conventions.

Rules declare each single-file static Parquet output directly. For datasets handed off through `.qs` manifests, the referenced batch Parquet files remain script-managed outputs; native model files are also written without separate output declarations.

`plot_evaluation` depends on training OOF meta predictions and model metadata. `plot_maps` and `plot_timeseries` depend on grid meta predictions; the map rule also reads the grid-site geometry. The [workflow figure](../../man/figures/pipeline_dag.svg) groups the plotting tier at the bottom for display without changing those dependencies.
