# Output artifacts

[Back to the project README](../README.md)

This guide describes files written beneath `output/`. Paths are relative to the repository root. See the [pipeline rules](../inst/rules/README.md) for producers and dependencies and the [script guide](../inst/scripts/README.md) for processing details.

## Artifact naming

Workflow data artifacts use this order:

```text
<representation>_<domain>_<role>[_<source-or-learner>][_<method>]_<extent>
```

- `domain`: `train` for monitoring-site source data and retained-training artifacts, including internal CV assessment rows; `test` for validation monitoring sites withheld from learner training; `grid` for prediction locations.
- `role`: `sites` for locations, `index` for site-time rows before covariates, `obs` for observed outcomes, `feat` for covariates, and `pred` for model predictions.
- `source-or-learner`: a source such as `aqs`, `geos`, or `hms`, or a learner stage such as `base` or `meta`. Omit the source for the merged feature dataset.
- `method`: required for prediction datasets. `oof` means assessment predictions stacked across folds. `mean` retains its historical name for validation/grid predictions; current final refits contain one model per learner, so no CV-fold averaging occurs. Both retain separate prediction columns for the learners passed to Spark.
- `extent`: `sp` for spatial, `tmpl` for temporal intermediates, and `sptmpl` for spatiotemporal data.
- `representation`: `sf`, `df`, `dt`, and `mat` identify in-memory structures; `tbl` identifies a lazy table. `db` identifies a path or vector of paths to an on-disk dataset. `chr`, `int`, and `list` identify metadata or collections. Intermediate objects may add descriptive qualifiers before the extent.

`grid` identifies the locations; `pred` identifies model-generated values. Covariates at grid sites use `grid_feat`, and predictions at those sites use `grid_pred`. Keep the top-level R artifact name, Snakemake input/output key, and serialized filename stem identical. Batch data files use shorter source-and-time names, while the manifest retains the full artifact name; for example, `db_grid_index_sptmpl.qs` references `index_<start>_<end>.parquet` files.

Static covariate artifacts use `_sp`: `db_train_feat_<source>_sp` and `db_grid_feat_<source>_sp`, with corresponding `df_`, `dt_`, or `list_` names for in-memory data and collections. The fixed 2020 population snapshot is spatial under this convention. The combined datasets retain `_sptmpl` because their rows represent site-time observations or prediction locations, with static values repeated across matching times. GMTED's internal cache files retain the shorter `gmted_<code>_<radius>.parquet` names; its declared outputs and rule keys use the full convention.

### Annual data filenames

Annual NLCD, NEI, and TRI datasets also use `_sptmpl` manifest names, with Parquet rows keyed by `site_id` and `year`. The following examples are relative to `output/<domain>/feat/`:

| Domain | Path | Contents |
| --- | --- | --- |
| Grid | `nlcd/nlcd_20180101_20181231.parquet` | 2018 land-cover predictors across configured radii |
| Grid | `nei/nei_20180101_20181231.parquet` | Values assigned to observation year 2018 from the 2017 inventory |
| Grid | `tri/raw/tri_2018_2018.parquet/` | Sedona TRI raw dataset for reporting year 2018, containing Parquet parts |
| Grid | `tri/join/*.parquet` | Reduced predictors across all configured sites and years, with `site_id` and `year` retained in each row |
| Train | `nlcd/v1/2018/nlcd_20180101_20181231.parquet` | Initial annual NLCD task |
| Train | `nei/v1/2018/nei_20180101_20181231.parquet` | Initial annual NEI task |
| Train | `tri/v1/2018/raw/tri_2018_2018.parquet` | Annual TRI raw file or dataset directory |
| Train | `tri/v1/join/*.parquet` | Migrated combined PCA baseline; later tasks use `tri/vN/<year>/join/` |

NLCD and NEI date stamps identify inclusive calendar-year coverage (`YYYY0101_YYYY1231`), unlike the exclusive end of hourly batch stamps. NEI filenames use the observation year, not the carried-forward inventory year. TRI raw dataset names are supplied by `sedona_tri()` and use reporting-year endpoints; the scripts accept both dataset directories and single-file outputs. With `batch = 1L`, each raw dataset covers one year. Reduced TRI files have Sedona-generated names and can contain multiple years. Training manifests retain applicable scores across versions, using one fixed PCA basis. Grid manifests list the newly written files from their current run. Legacy TRI `tri_raw_*` and `tri_pca_*` outputs are not migrated into this layout by the scripts.

## Training output versions

GEOS, HRRR, HMS, NLCD, NEI, and TRI retain completed tasks below `output/train/feat/<source>/vN/`. Hourly/daily task directories use `<start>_<exclusive-end>` from the task's actual hours; annual directories use the year. GEOS/HRRR tasks contain `raw/` and `join/`. HMS retains its raw date-range Parquet file and writes site-filtered results under `join/`. NLCD/NEI write annual files directly in the task directory. New TRI tasks contain `raw/` and `join/`; the migrated multi-year PCA baseline remains in `tri/v1/join/`.

Each completed task saves `list_train_feat_<source>_task_sptmpl.qs`, containing the exact request and final Parquet paths. These records survive replacement of top-level Snakemake manifests. The stable `db_train_feat_<source>_sptmpl.qs` manifests collect active files from all versions, including when a new schedule is empty. Use these manifests rather than recursively reading all raw, joined, and superseded files together.

`output/train/schedule/` holds the two schedules and `list_train_feat_schedule_state_tmpl.qs`. The state records the current request/version and last completed request; successful training merging in `c90_merge.R` advances completion after saving the merged-data manifest, before imputation. The AQS and training-merge rules pass this shared state path through `params.chr_train_feat_schedule_state_tmpl`; its contents are managed by the scripts and do not independently trigger Snakemake reruns. The two schedule files are declared AQS outputs. The one-time `list_train_feat_migration_v1_tmpl.qs` records original manifest contents and the relocation map. It is a migration record, not an active data manifest.

The initial TRI fit is retained in `tri/v1/list_train_feat_tri_pca.qs`; the public recipe output remains `tri/list_train_feat_tri_pca.qs` for grid consumers. Static data and AQS observation batches remain unversioned. Derived spacetime data also remain unversioned. Each domain retains `output/<domain>/feat/spacetime/list_<domain>_feat_spacetime_request_sptmpl.qs`, recording the full site set and dates used by its cache. A changed or missing request record causes that domain to regenerate all requested spacetime batches; the record is published after the batch files and manifest complete.

## Manifests and data files

A `db_*.parquet` file stores the data itself. Koppen-Geiger, ecoregions, gRoads, and population each declare one such file per domain; grid GMTED also declares a single Parquet file. These paths pass directly to the corresponding merge. A `db_*.qs` manifest stores Parquet paths as a vector or a named list of batch paths. Training observations and hourly/daily source covariates use batch names matching `chr_feat_stamp_tmpl` (240 hours); grid indices and hourly/daily source covariates use `chr_grid_stamp_tmpl` (24 hours). Annual manifests are flat vectors of file paths, independent of those hourly batch names. Training GMTED, merged datasets, split datasets, and imputed monitoring-site/grid data retain manifests of their generated paths. Consumers use `snakemake@input[[...]]` directly for Parquet outputs and `qs2::qs_read()` for path manifests.

Training preparation follows **merge → impute → split**, publishing these manifests under `output/train/feat/`:

| Manifest | Producer | Referenced data | Consumer |
| --- | --- | --- | --- |
| `db_train_feat_merge_sptmpl.qs` | `c90_merge.R` | Full merged monitoring-site data under `merge/<start>_<end>/` | `c91_impute.R`, `g01_sites.R` |
| `db_train_feat_impute_sptmpl.qs` | `c91_impute.R` | Full imputed dataset under `impute/run_<unique-id>/` | `c92_split.R` |
| `db_train_feat_split_sptmpl.qs` | `c92_split.R` | Retained training rows under `split/run_<unique-id>/` | Outer CV preparation, base tuning, and final refitting |

`c91_impute.R` also writes `chr_train_feat_yvar.qs`, `chr_train_feat_dvar.qs`, `chr_train_feat_xvar.qs`, and `list_train_feat_fits.qs`. These store the outcome, identifier, and predictor names and the fitted imputer. Imputation excludes the outcome but precedes the site split, so both eventual partitions already have imputed predictors. The saved fit is applied later to grid rows. Each imputation execution writes a new directory and publishes only that run's paths; its `run_` suffix is independent of source schedule versions.

Validation preparation publishes the following manifest under `output/test/feat/`, retaining the existing `test` naming:

| Manifest | Producer | Referenced data | Consumers |
| --- | --- | --- | --- |
| `db_test_feat_split_sptmpl.qs` | `c92_split.R` | Imputed validation rows and observed outcomes under `split/run_<unique-id>/` | `d05_refit.R`, `d06_eval.R`, `g02_eval.R` |

`d05_refit.R` writes final base/meta model metadata under `output/model/{base,meta}/refit/` and validation prediction manifests under `output/test/pred/{base,meta}/mean/`. The latter reference Parquet datasets in `refit/`, with fitting intermediates in `refit_by_model/`. `d06_eval.R` scores these saved predictions and writes per-learner plus ensemble metrics as `dt_test_eval_{base,meta}.qs` and `.csv` under `output/test/eval/{base,meta}/`. It does not create an additional validation feature dataset. `g02_eval.R` joins predictions to the validation split's observed outcomes and uses the saved metrics.

`e00_grid.R` publishes `sf_grid_sites_sp.qs` and `dt_grid_sites_sp.qs` under `output/grid/sites/`. The first holds H3 point geometry; the second holds `site_id`, `lon`, and `lat` without geometry. These spatial objects have no temporal dependency. `e01_grid.R` uses the coordinate table to write the full requested daily site-time batches and `db_grid_index_sptmpl.qs` under `output/grid/index/`. That index manifest feeds only `e90_merge.R`; extraction receives spatial sites and time requests separately.

Grid preparation follows the same merge/imputation separation, without a site split:

| Manifest under `output/grid/feat/` | Producer | Referenced data | Consumer |
| --- | --- | --- | --- |
| `db_grid_feat_merge_sptmpl.qs` | `e90_merge.R` | Merged grid batches under `merge/` | `e91_impute.R` |
| `db_grid_feat_impute_sptmpl.qs` | `e91_impute.R` | Current imputed parts under `impute/run_<unique-id>/` | `f01_base.R` |

Grid imputation applies the saved training fit and predictor order in bounded row chunks. It writes one Parquet part per chunk and publishes only the completed run's paths; older run directories are not included in the final manifest.

`output/train/feat/tri/list_train_feat_tri_pca.qs` stores fitted `recipes` objects and their raw input columns, study years, and decay ranges. It is a declared training-rule output and required grid-rule input, rather than a Parquet path manifest. Keep it with the annual TRI scores so the grid uses the same transformation as training.

Prediction directories follow the paths chosen by each stage: nested base predictions use `<Fold>/inner/<learner>/` and `<Fold>/outer/`, nested meta candidates use `cv/`, validation predictions use `refit/`, and grid predictions use `data/`. Fitting intermediates append `_by_model` to the prediction destination. Native boosters retain `rset_NNN_fold_NN.ubj` names. Candidate tuning predictions use `candidate_NNN`; outer base OOF and final base predictions use `base_NNN`; final meta predictions use `meta_NNN`. The current search produces three base prediction columns, eight local candidate columns per inner base search, and ten meta candidate columns.

Model metadata returned by `fit_xgb_spark()` contains the model index, ordered predictors, outcome, stage, passthrough selection, and sampling settings `fraction` and `train_seed`. Each model-index row records `n_train`, the actual number of analysis rows retained for that fit. Inner base fits record `fraction = 0.25`; outer base fits, meta CV, and final refits record `fraction = 1`. Assessment predictions cover all assessment rows in either case. Final `list_base_xgb_model` and `list_meta_xgb_model` metadata also save the selected parameter rows in `params`.

Base OOF, withheld-site, and grid prediction datasets also carry the 16 selected covariates listed in the [script guide](../inst/scripts/README.md#covariate-passthrough). They are added to the existing prediction write rather than saved as a separate merged dataset. Meta fitting reads those columns alongside base predictions and coordinates. Meta passthrough defaults to `NULL`, so those raw covariates are not retained in the final meta prediction output.

Current CV artifacts are `list_outer_cv_idx`, `list_inner_cv_idx`, and `list_base_params_static`. The base candidate grid is generated inside `d03_base.R`; the former standalone `output/cv/base/list_base_params_grid.qs` is no longer an active pipeline input or output. Base candidate and outer-fold metrics are retained inside `list_base_xgb_fit`; meta candidate/fold results are retained inside `list_meta_xgb_fit`, with pooled candidate scores also saved as `output/eval/meta/nested/dt_meta_xgb_eval.qs`. Validation metrics use `dt_test_eval_<stage>` under `output/test/eval/`. Calendar metadata retain `*_init_*` names and downloads use `list_dl_*`. Hourly batching uses two sets of four objects under `output/init/`:

| Object | Training features | Grid |
| --- | --- | --- |
| Full hourly sequence | `chr_feat_index_tmpl.qs` | `chr_grid_index_tmpl.qs` |
| Hours grouped into batches | `list_feat_index_tmpl.qs` | `list_grid_index_tmpl.qs` |
| Start/end boundaries | `list_feat_stamp_tmpl.qs` | `list_grid_stamp_tmpl.qs` |
| Batch names | `chr_feat_stamp_tmpl.qs` | `chr_grid_stamp_tmpl.qs` |

The old shared `chr_init_index_tmpl.qs`, `list_init_index_tmpl.qs`, `list_init_stamp_tmpl.qs`, and `chr_init_stamp_tmpl.qs` are no longer produced or consumed by the current rules.

Nested CV preparation saves `list_base_params_static.qs` and `list_outer_cv_idx.qs` under `output/cv/outer/`, followed by `list_inner_cv_idx.qs` under `output/cv/inner/`. The inner list is indexed first by outer fold and then by inner fold; each inner fold contains `analysis` and `assessment` site IDs from its outer analysis set. Existing files under `output/cv/base/` are legacy artifacts; current candidate parameters are retained in the nested fitting results. Legacy `list_base_cv_idx.qs` and `list_meta_cv_idx.qs` are not inputs to the current model rules.

The archived base/CV scripts have no producer rules. The active workflow uses nested base/meta results and final refit models; legacy OOF datasets and model metadata are separate historical artifacts.

`fit_base` runs `d03_base.R` to generate candidate configurations internally and write its outer OOF manifest to `output/train/pred/base/nested/db_train_pred_base_oof_sptmpl.qs` and results to `output/model/base/nested/list_base_xgb_fit.qs`. The latter is indexed by outer fold and retains `inner` candidate results, selected `params`, and the outer `fit` result. Predictions and native models use corresponding `<Fold>/inner/<learner>/` and `<Fold>/outer/` directories; the fitter also creates prediction directories ending in `_by_model`. Each model-fold directory retains `list_base_xgb_outer_fit.qs`. The final OOF manifest references only outer predictions. These stable paths are rewritten when the rule reruns; there is no per-fold resume mechanism. Nested outer models remain separate from the final full-training models used for validation and grid prediction.

`fit_meta` writes `output/train/pred/meta/nested/db_train_pred_meta_oof_sptmpl.qs`, referencing all candidate OOF columns under `cv/`. Its `output/model/meta/nested/list_meta_xgb_fit.qs` contains `fit`, pooled `eval`, and selected `params`; native candidate models live under its `cv/` directory. `dt_meta_xgb_eval.qs` is also saved under `output/eval/meta/nested/`. Selection uses pooled observation MAE, with ties resolved in parameter-grid order.

`fit_refit` writes `output/model/base/refit/list_base_xgb_model.qs` and `output/model/meta/refit/list_meta_xgb_model.qs`, with one final model per learner. Final base parameters minimize the observation-weighted inner-CV MAE across outer iterations; exact ties favor fewer rounds, shallower trees, then the lowest candidate ID. Meta parameters reuse the saved `fit_meta` selection. The aggregate base ranking `dt_base_refit_eval` remains in memory; selected parameter rows are saved in each final model metadata object's `params` element. The final base models use all retained training rows; the final meta model uses their base OOF features. These are the model inputs for both validation and grid prediction. Model outputs are not versioned with source `vN` directories and do not resume fitting from completed folds.

## Directory layout

```text
output/
├── init/                       # Shared calendar; separate feature/grid batches
├── download/                   # Download manifests; source files remain in input/
├── train/
│   ├── sites/                  # Full sites and retained sf_train_sites_split_sp.qs
│   ├── schedule/               # Daily/hourly and annual tasks; persistent state
│   ├── feat/                   # Spatiotemporal manifests and spatial source files
│   │   ├── db_train_obs_aqs_sptmpl.qs
│   │   ├── db_train_feat_nlcd_sptmpl.qs
│   │   ├── db_train_feat_nei_sptmpl.qs
│   │   ├── db_train_feat_tri_sptmpl.qs
│   │   ├── db_train_feat_gmted_sp.qs
│   │   ├── db_train_feat_koppengeiger_sp.parquet
│   │   ├── db_train_feat_ecoregions_sp.parquet
│   │   ├── db_train_feat_groads_sp.parquet
│   │   ├── db_train_feat_population_sp.parquet
│   │   ├── db_train_feat_merge_sptmpl.qs  # Full monitoring-site merge manifest
│   │   ├── db_train_feat_impute_sptmpl.qs # Full imputed monitoring-site data
│   │   ├── db_train_feat_split_sptmpl.qs  # Retained training rows
│   │   ├── chr_train_feat_yvar.qs
│   │   ├── chr_train_feat_dvar.qs
│   │   ├── chr_train_feat_xvar.qs
│   │   ├── list_train_feat_fits.qs       # Monitoring-site imputer for grid use
│   │   ├── aqs/                # aqs_<start>_<end>.parquet observations
│   │   ├── geos/               # vN/<start>_<end>/{raw,join}/ and task records
│   │   ├── hrrr/               # vN/<start>_<end>/{raw,join}/ and task records
│   │   ├── hms/                # vN/<start>_<end>/ raw files and join/
│   │   ├── nlcd/               # vN/<year>/ land-cover predictors
│   │   ├── nei/                # vN/<year>/ county inventory predictors
│   │   ├── tri/                # vN/<year>/{raw,join}/; v1 baseline and PCA basis
│   │   ├── gmted/              # Statistic/buffer cache files and join/ data
│   │   ├── spacetime/          # Derived hourly spacetime data
│   │   ├── merge/              # Joined monitoring-site data by 240-hour batch
│   │   ├── split/              # Retained training rows under run_<unique-id>/
│   │   └── impute/             # Separate run_<unique-id>/ Parquet datasets
│   └── pred/
│       ├── base/nested/        # OOF manifest; <Fold>/inner/ and outer/ predictions
│       └── meta/nested/        # Candidate OOF manifest; cv/ and cv_by_model/
├── test/
│   ├── sites/                  # sf_test_sites_split_sp.qs
│   ├── feat/
│   │   ├── db_test_feat_split_sptmpl.qs  # Imputed validation rows and outcomes
│   │   └── split/              # Validation rows under run_<unique-id>/
│   ├── pred/
│   │   ├── base/mean/          # Validation manifest; refit/ and refit_by_model/
│   │   └── meta/mean/          # Validation manifest; refit/ and refit_by_model/
│   └── eval/{base,meta}/        # dt_test_eval_<stage>.qs and .csv
├── grid/
│   ├── sites/                  # sf_grid_sites_sp.qs and dt_grid_sites_sp.qs
│   ├── index/                  # db_grid_index_sptmpl.qs and index_<start>_<end>.parquet
│   ├── feat/                   # Spatiotemporal manifests and spatial source files
│   │   ├── db_grid_feat_nlcd_sptmpl.qs
│   │   ├── db_grid_feat_nei_sptmpl.qs
│   │   ├── db_grid_feat_tri_sptmpl.qs
│   │   ├── db_grid_feat_gmted_sp.parquet
│   │   ├── db_grid_feat_koppengeiger_sp.parquet
│   │   ├── db_grid_feat_ecoregions_sp.parquet
│   │   ├── db_grid_feat_groads_sp.parquet
│   │   ├── db_grid_feat_population_sp.parquet
│   │   ├── db_grid_feat_merge_sptmpl.qs  # Pre-imputation merge manifest
│   │   ├── db_grid_feat_impute_sptmpl.qs        # Current imputed-data manifest
│   │   ├── geos/               # raw/ data and join/<start>_<end>/
│   │   ├── hrrr/               # raw/ data and join/<start>_<end>/
│   │   ├── hms/                # HMS batches
│   │   ├── nlcd/               # Annual predictors matching training columns
│   │   ├── nei/                # County totals by observation year
│   │   ├── tri/                # raw/ and join/ PCA scores across sites and years
│   │   ├── gmted/              # Statistic/buffer cache files
│   │   ├── spacetime/          # Derived hourly spacetime data
│   │   ├── merge/              # Joined grid Parquet data by 24-hour batch
│   │   └── impute/             # Separate run_<unique-id>/ Parquet datasets
│   └── pred/
│       ├── base/mean/          # db_grid_pred_base_mean_sptmpl.qs and data/
│       └── meta/mean/          # db_grid_pred_meta_mean_sptmpl.qs and data/
├── model/{base,meta}/
│   ├── nested/                # Candidate/fold native models and list_*_xgb_fit.qs
│   └── refit/                 # Final .ubj models and list_*_xgb_model.qs
├── cv/{outer,inner}/           # Fold indices and static parameters
├── eval/meta/nested/          # Pooled candidate scores: dt_meta_xgb_eval.qs
└── plots/                      # Seven PNGs and two GIFs declared by g01_plot.smk
```

## Tracking and referenced data

Only this README is tracked under `output/`; generated data and plots remain ignored by [.gitignore](../.gitignore). A QS path manifest does not contain the Parquet data itself. Its referenced files must remain available to downstream rules.

Snakemake does not inspect paths stored inside a QS manifest. If referenced Parquet files are removed while the manifest remains, the producer may still appear up to date. Explicitly force the affected producer with `--forcerun <rule>` or remove its manifest as part of a planned rebuild, then check a dry run before dispatch. For example, rebuilding grid GEOS joins requires scheduling `prepare_grid_feat_geos` as well as clearing the affected stale join caches.

Scheduling a rule does not bypass its internal cache checks. Grid GEOS and HRRR reuse any nonempty join batch directory without validating its schema or completeness. Their raw files can be retained for a join-only rebuild when sites, source data, and extraction settings are unchanged. Changes to sites, radii, variables, or source contents require reviewing the relevant caches even when their filenames still match. NLCD checks column alignment, but this does not validate cached values against changed sites or rasters. Training TRI reuses completed tasks and applies the fixed saved recipes to new raw rows. Grid TRI continues to reuse raw caches and apply the training recipes.

Training scheduling compares requested sites/dates with the shared completed baseline, backfilling added sites over previous periods and scheduling all current sites over added periods. It assumes unchanged existing site coordinates, calculation settings, and source definitions. Task records verify request identity and referenced-file existence, not a fresh scan of every Parquet key or value. Changing variables, radii, source data, or existing locations requires an explicit cache/baseline rebuild. Grid scheduling remains based on fixed-site time batches.

For all seven plot filenames and the animation periods, see [evaluation and plots](../inst/scripts/README.md#evaluation-and-plots). The default launcher serializes the six plotting rules with a shared `plot_slot` resource.

## Retention and cleanup

Compare completed manifests with their referenced files after the producing jobs finish. A missing manifest during a run does not establish that its Parquet files are unused: grid GEOS/HRRR can reuse finished join batches even before their final manifest has been written. Keep the current feature datasets, native boosters, model metadata, and TRI recipes needed by downstream jobs.

Keep `db_train_feat_merge_sptmpl.qs` and its files to repeat imputation, `db_train_feat_impute_sptmpl.qs` and its files to recreate the site split, and both split manifests and datasets for model fitting and validation. Preserve base OOF data for meta tuning and final meta refitting, final model metadata with its referenced native boosters for prediction, and `list_train_feat_fits.qs` for grid imputation. Keep `db_grid_feat_merge_sptmpl.qs` and its files to repeat grid imputation without merging again. Split and imputation stages retain older `run_*/` directories; compare them with successfully published current manifests before treating them as superseded.

Directories ending in `_by_model/` are fitting intermediates and can be removed after the corresponding combined OOF dataset and manifest have been successfully written and checked. They must remain available while fitting combines the learner columns. Base grid predictions are an intermediate input to meta prediction; removing them after successful meta prediction means recomputing them for future meta runs. Final meta predictions remain the inputs to grid plots.

Spark prediction writes replace their destination datasets. Source extraction instead reuses raw cache files, and joins can leave older UUID-named files behind after a rerun. Training task records select the current files for each task, and source manifests retain completed tasks across versions. Grid TRI manifests select only the current run's reduced files. Consumers should use these manifests rather than every file beneath a join directory. Prune superseded joined files against the newly completed manifests; retain reusable HRRR/GEOS, TRI raw, and static caches unless recalculation is acceptable. Check replacement outputs and manifests before pruning legacy annual files. Legacy development directories such as `output/base/` and old animation scratch/preview files are separate from the current artifact layout.
