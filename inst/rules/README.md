# Pipeline rules

[Back to the project README](../../README.md)

The root [Snakefile](../../Snakefile) loads these rule files and [config/config.yaml](../../config/config.yaml). Each script rule dispatches an R script from `inst/scripts/` through the named `beethoven` Conda environment. Paths below are relative to the repository root.

See the [script guide](../scripts/README.md) for processing details, the [output guide](../../output/README.md) for artifact conventions, and the [configuration guide](../../config/README.md) for runtime resources.

## Rule files

| File | Purpose |
| --- | --- |
| [a01_initiate.smk](a01_initiate.smk) | Initialize calendar and separate training/grid time batches |
| [b01_download.smk](b01_download.smk) | Download hourly, daily, annual, and static sources |
| [c01_calculate.smk](c01_calculate.smk) | Calculate and merge monitoring-site covariates, split training/test sites, and impute training predictors |
| [d01_model.smk](d01_model.smk) | Spatial CV, Spark models, and withheld-site prediction and evaluation |
| [e01_grid.smk](e01_grid.smk) | Prepare grid covariates, merge them, and apply the training imputation fit |
| [f01_predict.smk](f01_predict.smk) | Predict with base and meta learners |
| [g01_plot.smk](g01_plot.smk) | Plot site-hour contributions, withheld-site evaluation, grid maps, time series, and daily/hourly animations |

## Rule naming

Use `prepare_<domain>_<role>[_<source>]` for data-preparation rules, `cv_<role>` for CV folds and candidate preparation (`cv_outer`, `cv_inner`, `cv_params`), `fit_<learner>` for fitting, `predict_grid_<learner>` for grid prediction, and `plot_<product>` for plotting. PNG/GIF filename stems and rule output keys use the `gg_` prefix. The daily animation's current rule identifier is spelled `plot_daliy_animation`; use that exact name when selecting the target.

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
| train | `c` | `prepare_train_feat_split` | Separate training/test feature manifests and site objects under `output/{train,test}/feat/` and `output/{train,test}/sites/`. |
| train | `c` | `prepare_train_feat_impute` | `output/train/feat/db_train_feat_sptmpl.qs`, referencing the current `output/train/feat/impute/run_*/` dataset; variable-name objects and `list_train_feat_fits.qs` under `output/train/feat/`. |
| model | `d` | `cv_outer` | Outer-fold site indices and parameters under `output/cv/outer/`, consumed by `cv_inner`, `fit_base`, and `plot_sites`. |
| model | `d` | `cv_inner` | Inner-fold site indices nested by outer fold in `output/cv/inner/list_inner_cv_idx.qs`. |
| model | `d` | `cv_params` | Sampled candidate configurations in `output/cv/base/list_base_params_grid.qs`. |
| model | `d` | `fit_base` | Outer OOF manifest under `output/train/pred/base/nested/` and nested fitting results under `output/model/base/nested/`. |
| model | `d` | `fit_meta` | Meta OOF predictions, models, and metrics, using existing legacy base predictions and CV artifacts. |
| model | `d` | `fit_evaluation` | Withheld feature and base/meta prediction manifests under `output/test/feat/` and `output/test/pred/{base,meta}/mean/`; QS/CSV evaluation tables under `output/test/eval/{base,meta}/`. |
| grid | `e` | `prepare_grid_sites` | Spatial objects `sf_grid_sites_sp.qs` and `dt_grid_sites_sp.qs` under `output/grid/sites/`, generated by `e00_grid.R`. |
| grid | `e` | `prepare_grid_time_sites` | Full site-time index batches and `db_grid_index_sptmpl.qs` under `output/grid/index/`, generated by `e01_grid.R`. |
| grid | `e` | `prepare_grid_feat_geos`, `prepare_grid_feat_hrrr`, `prepare_grid_feat_hms` | Source covariates and path manifests under `output/grid/feat/`. |
| grid | `e` | `prepare_grid_feat_nlcd`, `prepare_grid_feat_nei`, `prepare_grid_feat_tri` | Annual Parquet path manifests `db_grid_feat_<source>_sptmpl.qs`; TRI references reduced files under `tri/join/` covering the full grid and configured years. |
| grid | `e` | `prepare_grid_feat_gmted` | `output/grid/feat/db_grid_feat_gmted_sp.parquet`, containing the joined spatial data. |
| grid | `e` | `prepare_grid_feat_koppengeiger`, `prepare_grid_feat_ecoregions`, `prepare_grid_feat_groads`, `prepare_grid_feat_population` | One `db_grid_feat_<source>_sp.parquet` file per source under `output/grid/feat/`. |
| grid | `e` | `prepare_grid_feat_spacetime` | Derived hourly covariates under `output/grid/feat/spacetime/` and their path manifest. |
| grid | `e` | `prepare_grid_feat_merge` | `output/grid/feat/db_grid_feat_merge_sptmpl.qs`, referencing `output/grid/feat/merge/`. |
| grid | `e` | `prepare_grid_feat_impute` | `output/grid/feat/db_grid_feat_sptmpl.qs`, referencing the current `output/grid/feat/impute/run_*/` dataset. |
| predict | `f` | `predict_grid_base` | `output/grid/pred/base/mean/db_grid_pred_base_mean_sptmpl.qs`. |
| predict | `f` | `predict_grid_meta` | `output/grid/pred/meta/mean/db_grid_pred_meta_mean_sptmpl.qs`. |
| plot | `g` | `plot_sites` | Site-hours map `gg_train_sites_hours_sp.png`, train/test map `gg_train_sites_split_sp.png`, and outer-fold map `gg_train_sites_outer_cv_sp.png`, all under `output/plots/`. |
| plot | `g` | `plot_evaluation` | Withheld-site meta evaluation plot `output/plots/gg_test_meta_mean_observed.png`. |
| plot | `g` | `plot_maps` | Ensemble and per-learner grid mean PNGs under `output/plots/`. |
| plot | `g` | `plot_timeseries` | Hourly ensemble time-series PNG under `output/plots/`. |
| plot | `g` | `plot_daliy_animation` | `output/plots/gg_grid_meta_daily.gif`, covering June–September 2018. |
| plot | `g` | `plot_hourly_animation` | `output/plots/gg_grid_meta_hourly.gif`, covering August 2018. |

`rule all` currently requests the inner-fold indices from `cv_inner`, the OOF manifest and fitting results from `fit_base`, the withheld-site features, predictions, and metrics produced by `fit_evaluation`, together with the site-hours, train/test split, and outer-fold maps from `plot_sites` and evaluation plot from `plot_evaluation`. Their dependencies include training preparation, outer-fold preparation, and nested base fitting and the remaining legacy model dependencies. Grid preparation, prediction, and grid plotting targets remain available explicitly. The six plotting rules together produce seven PNGs and two GIFs.

## Dependencies and file tracking

The deprecated `prepare_base_cv` and `prepare_meta_cv` rules and the legacy implementation of `fit_base` have been removed; their scripts are retained under `inst/archive/R/`. The current `fit_base` rule runs `d04_base.R` and writes separate nested outputs. `fit_meta`, `fit_evaluation`, and grid prediction still require their existing legacy inputs. Those saved artifacts are no longer generated by the workflow, so a checkout without them cannot run those downstream targets yet. The nested base-fitting branch has its own complete preparation dependencies.

`cv_params` runs `d03_params.R` with `params.int_base_iter` taken from configuration. The script currently overrides that count to one learner and defines four candidates per learner and seed `20260906`. Its 16-row grid uses depth 2–3 and 5–10 boosting rounds. `fit_base` runs `d04_base.R` from this sampled grid, both fold indices, the outer parameters, and the retained training-data manifest. It selects settings by pooled inner MAE, refits on each full outer analysis set, and publishes outer OOF predictions. With five outer and four inner folds, this runs 80 inner fits and five outer refits. The learner count is tracked on `cv_params`, not on the fold-generation rules. Spark connection-file paths are rule parameters because they describe the runtime connection rather than training data. No nested output currently feeds the existing meta or evaluation rules.

`cv_inner` runs `d02_inner.R` using the outer-fold parameters and indices from `cv_outer` and the retained training-site geometry. It creates four inner folds per outer analysis set with the configured 50 km buffer. Both fold scripts use `beethoven::assert_cv_folds()`; inner checks permit analysis exclusions caused by buffering. Reinstall the package after changing this helper. The nested fold artifacts are included in the default endpoint, while the remaining meta/evaluation rules retain their saved legacy inputs.

`initiate_calendar` declares `config/config.yaml` as `input.chr_config_file` and passes the configured start/end dates through `params`. Updating the YAML can trigger initialization through the file dependency even when prior parameter metadata is missing. Any YAML edit can cause this, including unrelated settings; downstream task and cache checks determine which calculations are reused.

AQS preparation declares all 12 download manifests as inputs, so it waits for the four hourly/daily sources, three annual sources, and five static downloads before producing the training sites. Non-AQS download manifests are marked `ancient()` in this rule to ignore their timestamps as rerun triggers. Static and derived covariate rules depend on the full resulting sites. GEOS, HRRR, and HMS consume `list_train_feat_schedule_daily_tmpl.qs`; NLCD, NEI, and TRI consume `list_train_feat_schedule_annual_tmpl.qs`. These six scripts call the installed `beethoven::task_directory()`, `task_read()`, `task_save()`, and `source_manifest()` functions for task-path and manifest bookkeeping. Reinstall the package after changing these functions before rerunning the pipeline. Static download rules also depend on the initialized dates, although their scripts use fixed source selections.

`prepare_train_feat_merge` runs `c90_merge.R` and advances the scheduling state's completed baseline only after all source dependencies and final joins succeed and the merged-data manifest is saved. The state and per-task records are persistent script-managed files, not disposable Snakemake outputs. A failed source or merge leaves the previous completed baseline intact.

Both `prepare_train_obs_aqs` and `prepare_train_feat_merge` supply `output/train/schedule/list_train_feat_schedule_state_tmpl.qs` through `params.chr_train_feat_schedule_state_tmpl`. Their R scripts read the path from `snakemake@params`: AQS preparation updates the requested state, and the final merge updates completion. Because both scripts update this shared file, it is not declared as an input or output of either rule. Passing its path through `params` makes the location explicit; changes to the file's contents alone do not trigger reruns. The two schedule files remain declared AQS outputs and temporal-source inputs.

`prepare_train_feat_split` runs `c91_split.R` to publish separate retained-training and withheld-test manifests and site objects. `prepare_train_feat_impute` runs `c92_impute.R` on the training split, publishing the completed training-data manifest, variable definitions, and saved imputation fit. `fit_evaluation` consumes the withheld split, saved fit, variable definitions, and both model lists; it publishes test-feature and prediction manifests and QS/CSV metrics without fitting new learners. These stages do not update the scheduling state. Grid preparation uses `prepare_grid_feat_merge` (`e90_merge.R`) followed by `prepare_grid_feat_impute` (`e92_impute.R`). Grid imputation declares the merged manifest, training predictor/identifier definitions, and saved training imputation fit as inputs. It applies that fit in row batches controlled by `params.int_grid_impute_batch` (50,000 by default), then publishes the final grid-feature manifest. Updating the training fit therefore invalidates grid imputation and downstream predictions without directly invalidating grid extraction.

Both spacetime rules record their sites and full date range in `output/<domain>/feat/spacetime/list_<domain>_feat_spacetime_request_sptmpl.qs`. These script-managed records permit reuse only when the request matches and each batch file exists. A changed or missing record causes all requested batches to be regenerated with one consistent trend reference. The record is saved after the batches and manifest complete.

The initialization rules provide a shared calendar and separate batch definitions for training observations/features and the prediction grid. Downstream scripts select the corresponding domain's stamps and manifest entries. See [calendar and batches](../scripts/README.md#calendar-and-batches) for their boundary conventions and [configuration and execution](../../config/README.md#slurm-launcher) for restarting interrupted requests.

`prepare_grid_sites` runs `e00_grid.R` without calendar or model dependencies, tracking the source directory and H3 resolution through parameters. It writes the spatial geometry and coordinate table. `prepare_grid_time_sites` runs `e01_grid.R` from that coordinate table and the initialized grid hours and batch names. Date-only extensions therefore rebuild the temporal index without rewriting the spatial grid. Only `prepare_grid_feat_merge` consumes the expanded site-time index; extraction scripts receive locations and dates or years separately.

Grid GEOS and HRRR extraction depend on the training scripts' `list_iter_*` outputs to share variable definitions. Grid GMTED defines its statistics locally and uses the configured radii, without a training-iterator dependency. Grid NLCD requires `db_train_feat_nlcd_sptmpl.qs` for the training column schema. Grid TRI requires the saved `list_train_feat_tri_pca.qs` recipes to apply the training transformation. Both feature-merge rules consume their domain's NLCD, NEI, and TRI manifests as annual inputs.

`predict_grid_base` requires imputed grid features and saved base models, but no meta-model dependency; it can overlap with meta fitting. `predict_grid_meta` waits for both base grid predictions and saved meta models. These dependencies allow overlap without guaranteeing sufficient local or Spark resources for every eligible job. The launcher's `--keep-going` lets independent branches continue after a failure while dependent rules remain blocked.

Rules declare each single-file static Parquet output directly. For datasets handed off through `.qs` manifests, the referenced batch Parquet files remain script-managed outputs; native model files are also written without separate output declarations. The training TRI recipe file is an explicit rule output and grid TRI input, so updating it schedules the grid transformation again. Deleting Parquet files without invalidating or forcing their manifest-producing rule does not schedule reconstruction automatically; see [tracking and referenced data](../../output/README.md#tracking-and-referenced-data).

`plot_sites` depends on the full AQS site geometry, merged feature manifest, both split-site geometry files, and `list_outer_cv_idx.qs` from `cv_outer`. All three maps are included in `rule all`. The site-hours map counts each site/time combination once; the split map distinguishes training and test sites; the outer-fold map shows analysis and assessment sites with counts in each panel. Outer-fold preparation writes to `output/cv/outer/` and has no model-fitting dependencies. The remaining meta/evaluation rules continue to use their saved legacy inputs.

`plot_evaluation` depends on the withheld meta prediction manifest and metrics from `fit_evaluation`, the withheld feature manifest containing observations, and model metadata. It joins observations by site/time and labels panels with the saved full-test metrics. The four grid-plotting rules depend on grid meta predictions; maps and both animations also read grid-site geometry. Every plot declares `plot_slot=1`, and `run.sh` limits the shared resource to one slot. Plotting jobs therefore run one at a time, in an unspecified eligible order, while unrelated rules may proceed. This scheduling limit adds no file dependencies.

## Workflow graph

[inst/devel/snakevision.sh](../devel/snakevision.sh) builds the full workflow graph by discovering every target rule with Snakemake's `--list-target-rules`. Every current workflow rule is targetable by name. The endpoint-only `all` rule is excluded, so changing its inputs does not change the diagram's scope. The graph includes training merge, split, and imputation, both model stages, withheld-site evaluation, separate spatial-grid and temporal-index preparation, grid covariates and imputation, grid prediction, and plotting. Run the builder without target arguments.

```bash
bash inst/devel/snakevision.sh
```

The builder requests Snakemake's DOT rule graph and renders it with Snakevision; it does not execute pipeline jobs. It writes `man/figures/pipeline_rulegraph.dot` and [man/figures/pipeline_dag.svg](../../man/figures/pipeline_dag.svg). Regenerate the figure after changing rule dependencies. The display order is initialization, downloads, training preparation, CV preparation and fitting, grid preparation, grid prediction, and plotting, subject to topological ordering. Specific stage prefixes take precedence over the generic `prepare_` prefix, keeping grid preparation below fitting. These display priorities do not add dependencies or change execution concurrency. The graph displays dependencies, not scheduling constraints such as `plot_slot` or the available CPU count. Rendering dependencies are listed in the [environment guide](../conda/README.md#dependency-scope).
