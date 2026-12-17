# Pipeline rules

[Back to the project README](../../README.md)

The root [Snakefile](../../Snakefile) loads these rule files and [config/config.yaml](../../config/config.yaml). Each script rule dispatches an R script from `inst/scripts/` through the named `beethoven` Conda environment. Paths below are relative to the repository root.

See the [script guide](../scripts/README.md) for processing details, the [output guide](../../output/README.md) for artifact conventions, and the [configuration guide](../../config/README.md) for runtime resources.

## Rule files

| File | Purpose |
| --- | --- |
| [a01_initiate.smk](a01_initiate.smk) | Initialize calendar and separate training/grid time batches |
| [b01_download.smk](b01_download.smk) | Download hourly, daily, annual, and static sources |
| [c01_calculate.smk](c01_calculate.smk) | Calculate, merge, and impute monitoring-site covariates |
| [d01_model.smk](d01_model.smk) | Spatial CV and Spark models |
| [e01_grid.smk](e01_grid.smk) | Prepare grid and covariates |
| [f01_predict.smk](f01_predict.smk) | Predict with base and meta learners |
| [g01_plot.smk](g01_plot.smk) | Plot OOF evaluation, maps, time series, and daily/hourly animations |

## Rule naming

Use `prepare_<domain>_<role>[_<source>]` for data-preparation rules, `prepare_<learner>_cv` for CV, `fit_<learner>` for fitting, `predict_grid_<learner>` for grid prediction, and `plot_<product>` for plotting. PNG/GIF filename stems and rule output keys use the `gg_` prefix. The daily animation's current rule identifier is spelled `plot_daliy_animation`; use that exact name when selecting the target.

Snakemake sections use labelled dashed comment separators padded to 88 characters.

## Rules and outputs

| Tier | Script prefix | Rules | Principal outputs |
| --- | --- | --- | --- |
| initiate | `a` | `initiate_calendar` | Dates, years, and date chunks under `output/init/`. |
| initiate | `a` | `initiate_batch` | Separate `*_feat_*` (240-hour) and `*_grid_*` (24-hour) indices, batches, and UTC boundaries under `output/init/`. |
| download | `b` | `download_aqs`, `download_geos`, `download_hrrr`, `download_hms` | Download manifests under `output/download/`. |
| download | `b` | `download_nlcd`, `download_nei`, `download_tri` | Annual-source download manifests under `output/download/`. |
| download | `b` | `download_gmted`, `download_koppengeiger`, `download_ecoregions`, `download_groads`, `download_population` | Static-source download manifests under `output/download/`. |
| train | `c` | `prepare_train_obs_aqs` | Monitoring locations under `output/train/sites/`, observation batches under `output/train/feat/aqs/`, and `db_train_obs_aqs_sptmpl.qs` under `output/train/feat/`; daily/hourly and annual calculation schedules under `output/train/schedule/`. |
| train | `c` | `prepare_train_feat_geos`, `prepare_train_feat_hrrr`, `prepare_train_feat_hms` | Source covariates and path manifests under `output/train/feat/`. |
| train | `c` | `prepare_train_feat_nlcd`, `prepare_train_feat_nei`, `prepare_train_feat_tri` | Annual Parquet path manifests `db_train_feat_<source>_sptmpl.qs`; TRI also declares `output/train/feat/tri/list_train_feat_tri_pca.qs`. |
| train | `c` | `prepare_train_feat_gmted` | `output/train/feat/db_train_feat_gmted_sp.qs`, referencing the joined spatial data under `gmted/join/`. |
| train | `c` | `prepare_train_feat_koppengeiger`, `prepare_train_feat_ecoregions`, `prepare_train_feat_groads`, `prepare_train_feat_population` | One `db_train_feat_<source>_sp.parquet` file per source under `output/train/feat/`. |
| train | `c` | `prepare_train_feat_spacetime` | Derived hourly covariates under `output/train/feat/spacetime/` and their path manifest. |
| train | `c` | `prepare_train_feat_merge` | `output/train/feat/db_train_feat_merge_sptmpl.qs`, referencing merged batches under `output/train/feat/merge/`. |
| train | `c` | `prepare_train_feat_impute` | `output/train/feat/db_train_feat_sptmpl.qs`, referencing the current `output/train/feat/impute/run_*/` dataset; `chr_train_feat_yvar.qs`, `chr_train_feat_dvar.qs`, and `chr_train_feat_xvar.qs` under `output/train/feat/`. |
| model | `d` | `prepare_base_cv`, `prepare_meta_cv` | CV indices under `output/cv/{base,meta}/`; shared parameters under `output/cv/base/`. |
| model | `d` | `fit_base`, `fit_meta` | OOF predictions under `output/train/pred/{base,meta}/oof/`, models under `output/model/{base,meta}/`, and metrics under `output/eval/{base,meta}/`. |
| grid | `e` | `prepare_grid_sites` | Sampled CONUS H3 center points under `output/grid/sites/` and a manifest of site-time Parquet batches under `output/grid/index/`. |
| grid | `e` | `prepare_grid_feat_geos`, `prepare_grid_feat_hrrr`, `prepare_grid_feat_hms` | Source covariates and path manifests under `output/grid/feat/`. |
| grid | `e` | `prepare_grid_feat_nlcd`, `prepare_grid_feat_nei`, `prepare_grid_feat_tri` | Annual Parquet path manifests `db_grid_feat_<source>_sptmpl.qs`; TRI references reduced files under `tri/join/` covering the full grid and configured years. |
| grid | `e` | `prepare_grid_feat_gmted` | `output/grid/feat/db_grid_feat_gmted_sp.parquet`, containing the joined spatial data. |
| grid | `e` | `prepare_grid_feat_koppengeiger`, `prepare_grid_feat_ecoregions`, `prepare_grid_feat_groads`, `prepare_grid_feat_population` | One `db_grid_feat_<source>_sp.parquet` file per source under `output/grid/feat/`. |
| grid | `e` | `prepare_grid_feat_spacetime` | Derived hourly covariates under `output/grid/feat/spacetime/` and their path manifest. |
| grid | `e` | `prepare_grid_feat` | `output/grid/feat/db_grid_feat_sptmpl.qs`, referencing `output/grid/feat/merge/`. |
| predict | `f` | `predict_grid_base` | `output/grid/pred/base/mean/db_grid_pred_base_mean_sptmpl.qs`. |
| predict | `f` | `predict_grid_meta` | `output/grid/pred/meta/mean/db_grid_pred_meta_mean_sptmpl.qs`. |
| plot | `g` | `plot_evaluation` | Observed-versus-predicted OOF meta evaluation PNG under `output/plots/`. |
| plot | `g` | `plot_maps` | Ensemble and per-learner grid mean PNGs under `output/plots/`. |
| plot | `g` | `plot_timeseries` | Hourly ensemble time-series PNG under `output/plots/`. |
| plot | `g` | `plot_daliy_animation` | `output/plots/gg_grid_meta_daily.gif`, covering June–September 2018. |
| plot | `g` | `plot_hourly_animation` | `output/plots/gg_grid_meta_hourly.gif`, covering August 2018. |

`rule all` currently requests `output/train/feat/db_train_feat_merge_sptmpl.qs`, produced by `prepare_train_feat_merge`. This endpoint covers downloads, covariate calculation, and merging. Select `prepare_train_feat_impute` to continue through training-feature imputation and publish `db_train_feat_sptmpl.qs`. Select downstream rule or file targets explicitly to run modelling, grid preparation, prediction, or plotting. The five plotting rules together produce four PNGs and two GIFs; they remain available but are not current default endpoints.

## Dependencies and file tracking

`initiate_calendar` declares `config/config.yaml` as `input.chr_config_file` and passes the configured start/end dates through `params`. Updating the YAML can trigger initialization through the file dependency even when prior parameter metadata is missing. Any YAML edit can cause this, including unrelated settings; downstream task and cache checks determine which calculations are reused.

AQS preparation declares all 12 download manifests as inputs, so it waits for the four hourly/daily sources, three annual sources, and five static downloads before producing the training sites. Non-AQS download manifests are marked `ancient()` in this rule to ignore their timestamps as rerun triggers. Static and derived covariate rules depend on the full resulting sites. GEOS, HRRR, and HMS consume `list_train_feat_schedule_daily_tmpl.qs`; NLCD, NEI, and TRI consume `list_train_feat_schedule_annual_tmpl.qs`. These six scripts call the installed `beethoven::task_directory()`, `task_read()`, `task_save()`, and `source_manifest()` functions for task-path and manifest bookkeeping. Reinstall the package after changing these functions before rerunning the pipeline. Static download rules also depend on the initialized dates, although their scripts use fixed source selections.

`prepare_train_feat_merge` runs `c90_merge.R` and advances the scheduling state's completed baseline only after all source dependencies and final joins succeed and the merged-data manifest is saved. The state and per-task records are persistent script-managed files, not disposable Snakemake outputs. A failed source or merge leaves the previous completed baseline intact.

Both `prepare_train_obs_aqs` and `prepare_train_feat_merge` supply `output/train/schedule/list_train_feat_schedule_state_tmpl.qs` through `params.chr_train_feat_schedule_state_tmpl`. Their R scripts read the path from `snakemake@params`: AQS preparation updates the requested state, and the final merge updates completion. Because both scripts update this shared file, it is not declared as an input or output of either rule. Passing its path through `params` makes the location explicit; changes to the file's contents alone do not trigger reruns. The two schedule files remain declared AQS outputs and temporal-source inputs.

`prepare_train_feat_impute` runs `c91_impute.R` with `db_train_feat_merge_sptmpl.qs` as its sole input. It writes the imputed-data manifest and the outcome, identifier/drop, and predictor-name objects consumed by base CV preparation and fitting. It does not update the scheduling state. When upstream inputs remain up to date, a failed imputation can rerun from the saved merged data without recalculating covariates or repeating the merge. Grid preparation continues to use `prepare_grid_feat`, now dispatched through `e90_merge.R`, and publishes its merged-data manifest directly.

The initialization rules provide a shared calendar and separate batch definitions for training observations/features and the prediction grid. Downstream scripts select the corresponding domain's stamps and manifest entries. See [calendar and batches](../scripts/README.md#calendar-and-batches) for their boundary conventions and [configuration and execution](../../config/README.md#slurm-launcher) for restarting interrupted requests.

`prepare_grid_sites` depends only on the initialized grid batches, so grid construction can overlap with training. Grid GEOS, HRRR, and GMTED extraction depend on the training scripts' `list_iter_*` outputs to share variable definitions. Grid NLCD requires `db_train_feat_nlcd_sptmpl.qs` for the training column schema. Grid TRI requires the saved `list_train_feat_tri_pca.qs` recipes to apply the training transformation. Both feature-merge rules consume their domain's NLCD, NEI, and TRI manifests as annual inputs.

`predict_grid_base` requires merged grid features and saved base models, but no meta-model dependency; it can overlap with meta fitting. `predict_grid_meta` waits for both base grid predictions and saved meta models. These dependencies allow overlap without guaranteeing sufficient local or Spark resources for every eligible job. The launcher's `--keep-going` lets independent branches continue after a failure while dependent rules remain blocked.

Rules declare each single-file static Parquet output directly. For datasets handed off through `.qs` manifests, the referenced batch Parquet files remain script-managed outputs; native model files are also written without separate output declarations. The training TRI recipe file is an explicit rule output and grid TRI input, so updating it schedules the grid transformation again. Deleting Parquet files without invalidating or forcing their manifest-producing rule does not schedule reconstruction automatically; see [tracking and referenced data](../../output/README.md#tracking-and-referenced-data).

`plot_evaluation` depends on training OOF meta predictions and model metadata. The other four plotting rules depend on grid meta predictions; maps and both animations also read grid-site geometry. Every plot declares `plot_slot=1`, and `run.sh` limits the shared resource to one slot. Plotting jobs therefore run one at a time, in an unspecified eligible order, while unrelated rules may proceed. This scheduling limit adds no file dependencies.

## Workflow graph

[inst/devel/snakevision.sh](../devel/snakevision.sh) builds the full workflow graph by discovering every target rule with Snakemake's `--list-target-rules`. Every current workflow rule is targetable by name. The endpoint-only `all` rule is excluded, so changing its inputs does not change the diagram's scope. The graph includes training merge, split, and imputation, both model stages, grid preparation and prediction, and plotting. Run the builder without target arguments.

```bash
bash inst/devel/snakevision.sh
```

The builder requests Snakemake's DOT rule graph and renders it with Snakevision; it does not execute pipeline jobs. It writes `man/figures/pipeline_rulegraph.dot` and [man/figures/pipeline_dag.svg](../../man/figures/pipeline_dag.svg). Regenerate the figure after changing rule dependencies. The display order is initialization, downloads, training preparation, CV preparation and fitting, grid preparation, grid prediction, and plotting, subject to topological ordering. Specific stage prefixes take precedence over the generic `prepare_` prefix, keeping grid preparation below fitting. These display priorities do not add dependencies or change execution concurrency. The graph displays dependencies, not scheduling constraints such as `plot_slot` or the available CPU count. Rendering dependencies are listed in the [environment guide](../conda/README.md#dependency-scope).
