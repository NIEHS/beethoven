# Output artifacts

[Back to the project README](../README.md)

This guide describes files written beneath `output/`. Paths are relative to the repository root. See the [pipeline rules](../inst/rules/README.md) for producers and dependencies and the [script guide](../inst/scripts/README.md) for processing details.

## Artifact naming

Workflow data artifacts use this order:

```text
<representation>_<domain>_<role>[_<source-or-learner>][_<method>]_<extent>
```

- `domain`: `train` for monitoring-site source data and retained-training artifacts, including internal CV assessment rows; `test` for withheld monitoring sites; `grid` for prediction locations.
- `role`: `sites` for locations, `index` for site-time rows before covariates, `obs` for observed outcomes, `feat` for covariates, and `pred` for model predictions.
- `source-or-learner`: a source such as `aqs`, `geos`, or `hms`, or a learner stage such as `base` or `meta`. Omit the source for the merged feature dataset.
- `method`: required for prediction datasets. `oof` means held-out predictions stacked across folds; `mean` means the equal-weight fold mean within each learner. Both retain separate prediction columns for the learners passed to Spark.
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

A `db_*.parquet` file stores the data itself. Koppen-Geiger, ecoregions, gRoads, and population each declare one such file per domain; grid GMTED also declares a single Parquet file. These paths pass directly to the corresponding merge. A `db_*.qs` manifest stores Parquet paths as a vector or a named list of batch paths. Training observations and hourly/daily source covariates use batch names matching `chr_feat_stamp_tmpl` (240 hours); grid indices and hourly/daily source covariates use `chr_grid_stamp_tmpl` (24 hours). Annual manifests are flat vectors of file paths, independent of those hourly batch names. Training GMTED, merged datasets, split datasets, and imputed training/test/grid data retain manifests of their generated paths. Consumers use `snakemake@input[[...]]` directly for Parquet outputs and `qs2::qs_read()` for path manifests.

Training preparation publishes these dataset manifests under `output/train/feat/`:

| Manifest | Producer | Referenced data | Consumer |
| --- | --- | --- | --- |
| `db_train_feat_merge_sptmpl.qs` | `c90_merge.R` | Merged data before splitting under `merge/<start>_<end>/` | `c91_split.R` |
| `db_train_feat_split_sptmpl.qs` | `c91_split.R` | Retained training rows | `c92_impute.R` |
| `db_train_feat_sptmpl.qs` | `c92_impute.R` | Current imputed dataset under `impute/run_<unique-id>/` | Base CV preparation and fitting |

`c92_impute.R` also writes `chr_train_feat_yvar.qs`, `chr_train_feat_dvar.qs`, `chr_train_feat_xvar.qs`, and the saved imputation model `list_train_feat_fits.qs` under the same directory. The three character-vector objects store the outcome, identifier/drop, and predictor column names, respectively. Each imputation run writes to a new directory, and the final manifest references only that run's Parquet parts. The `run_` suffix identifies an imputation execution independently of the source schedules' `vN` versions. Withheld-site preparation publishes these manifests under `output/test/feat/`:

| Manifest | Producer | Referenced data | Consumer |
| --- | --- | --- | --- |
| `db_test_feat_split_sptmpl.qs` | `c91_split.R` | Withheld rows and observed outcomes under `split/run_<unique-id>/` | `d05_eval.R`, `g02_eval.R` |
| `db_test_feat_sptmpl.qs` | `d05_eval.R` | Imputed withheld predictors under `impute/run_<unique-id>/` | Base prediction within `d05_eval.R` |

`d05_eval.R` applies `list_train_feat_fits.qs` without refitting and excludes the outcome from its prediction inputs. It writes base/meta prediction manifests under `output/test/pred/{base,meta}/mean/` and per-learner plus ensemble metrics as `dt_test_eval_{base,meta}.qs` and `.csv` under `output/test/eval/{base,meta}/`. `g02_eval.R` joins the withheld predictions to the observed outcomes in the split dataset and uses these saved test metrics.

`e00_grid.R` publishes `sf_grid_sites_sp.qs` and `dt_grid_sites_sp.qs` under `output/grid/sites/`. The first holds H3 point geometry; the second holds `site_id`, `lon`, and `lat` without geometry. These spatial objects have no temporal dependency. `e01_grid.R` uses the coordinate table to write the full requested daily site-time batches and `db_grid_index_sptmpl.qs` under `output/grid/index/`. That index manifest feeds only `e90_merge.R`; extraction receives spatial sites and time requests separately.

Grid preparation follows the same merge/imputation separation, without a site split:

| Manifest under `output/grid/feat/` | Producer | Referenced data | Consumer |
| --- | --- | --- | --- |
| `db_grid_feat_merge_sptmpl.qs` | `e90_merge.R` | Merged grid batches under `merge/` | `e92_impute.R` |
| `db_grid_feat_sptmpl.qs` | `e92_impute.R` | Current imputed parts under `impute/run_<unique-id>/` | `f01_base.R` |

Grid imputation applies the saved training fit and predictor order in bounded row chunks. It writes one Parquet part per chunk and publishes only the completed run's paths; older run directories are not included in the final manifest.

`output/train/feat/tri/list_train_feat_tri_pca.qs` stores fitted `recipes` objects and their raw input columns, study years, and decay ranges. It is a declared training-rule output and required grid-rule input, rather than a Parquet path manifest. Keep it with the annual TRI scores so the grid uses the same transformation as training.

Prediction manifests sit alongside a `data/` subdirectory holding the combined predictions. Training also retains per-learner OOF datasets under `data_by_model/`, which Spark reads back when combining prediction columns. Model metadata retain `list_base_xgb_model` and `list_meta_xgb_model`, containing the fold index, ordered predictor names, outcome, learner stage, and passthrough selection. Native model files retain `rset_NNN_fold_NN.ubj`. Prediction columns retain `base_NNN` and `meta_NNN` in training, test, and grid datasets so saved models receive the expected features.

Base OOF, withheld-site, and grid prediction datasets also carry the 16 selected covariates listed in the [script guide](../inst/scripts/README.md#covariate-passthrough). They are added to the existing prediction write rather than saved as a separate merged dataset. Meta fitting reads those columns alongside base predictions and coordinates. Meta passthrough defaults to `NULL`, so those raw covariates are not retained in the final meta prediction output.

CV artifacts use `list_<learner>_cv_idx` and `list_base_params_static`. Internal fold metrics use `dt_<learner>_xgb_eval` under `output/eval/`; withheld-site metrics use `dt_test_eval_<learner>` under `output/test/eval/`. Calendar metadata retain `*_init_*` names and downloads use `list_dl_*`. Hourly batching uses two sets of four objects under `output/init/`:

| Object | Training features | Grid |
| --- | --- | --- |
| Full hourly sequence | `chr_feat_index_tmpl.qs` | `chr_grid_index_tmpl.qs` |
| Hours grouped into batches | `list_feat_index_tmpl.qs` | `list_grid_index_tmpl.qs` |
| Start/end boundaries | `list_feat_stamp_tmpl.qs` | `list_grid_stamp_tmpl.qs` |
| Batch names | `chr_feat_stamp_tmpl.qs` | `chr_grid_stamp_tmpl.qs` |

The old shared `chr_init_index_tmpl.qs`, `list_init_index_tmpl.qs`, `list_init_stamp_tmpl.qs`, and `chr_init_stamp_tmpl.qs` are no longer produced or consumed by the current rules.

Nested CV preparation saves `list_base_params_static.qs` and `list_outer_cv_idx.qs` under `output/cv/outer/`, followed by `list_inner_cv_idx.qs` under `output/cv/inner/`. The inner list is indexed first by outer fold and then by inner fold; each inner fold contains `analysis` and `assessment` site IDs from its outer analysis set. These fold artifacts are separate from the legacy CV objects under `output/cv/{base,meta}/`; `output/cv/base/` also holds the active nested candidate grid.

The archived base/CV scripts no longer have producer rules. Keep the legacy `output/cv/base/list_base_params_static.qs`, `list_base_cv_idx.qs`, `output/cv/meta/list_meta_cv_idx.qs`, base OOF predictions, and saved base models when retaining the old workflow artifacts. The remaining meta/evaluation/grid rules still consume the applicable saved inputs; they cannot regenerate missing legacy base or CV artifacts.

`cv_params` runs `d03_params.R` to save sampled candidate data frames by learner in `output/cv/base/list_base_params_grid.qs`. `fit_base` runs `d04_base.R` to write its outer OOF manifest to `output/train/pred/base/nested/db_train_pred_base_oof_sptmpl.qs` and results to `output/model/base/nested/list_base_xgb_fit.qs`. The latter is indexed by outer fold and retains `inner` candidate results, selected `params`, and the outer `fit` result. Predictions and native models use corresponding `<Fold>/inner/<learner>/` and `<Fold>/outer/` directories; the fitter also creates prediction directories ending in `_by_model`. Each model-fold directory retains `list_base_xgb_outer_fit.qs`. The final OOF manifest references only outer predictions. These stable paths are rewritten when the rule reruns; there is no per-fold resume mechanism. Existing base/meta model artifacts remain separate, and nested outer models are not the final full-training models required for external validation.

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
│   │   ├── db_train_feat_split_sptmpl.qs  # Retained training rows
│   │   ├── db_train_feat_sptmpl.qs        # Current imputed-data manifest
│   │   ├── chr_train_feat_yvar.qs
│   │   ├── chr_train_feat_dvar.qs
│   │   ├── chr_train_feat_xvar.qs
│   │   ├── list_train_feat_fits.qs       # Training imputation fit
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
│       ├── base/oof/           # Manifest, data/, and data_by_model/
│       ├── base/nested/        # Nested OOF manifest; inner and outer predictions
│       └── meta/oof/           # Manifest, data/, and data_by_model/
├── test/
│   ├── sites/                  # sf_test_sites_split_sp.qs
│   ├── feat/
│   │   ├── db_test_feat_split_sptmpl.qs  # Withheld rows including outcomes
│   │   ├── db_test_feat_sptmpl.qs        # Imputed predictors without outcomes
│   │   ├── split/              # Withheld rows under run_<unique-id>/
│   │   └── impute/             # Predictors under run_<unique-id>/
│   ├── pred/
│   │   ├── base/mean/          # Test prediction manifest and data/
│   │   └── meta/mean/          # Test prediction manifest and data/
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
│   │   ├── db_grid_feat_sptmpl.qs        # Current imputed-data manifest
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
├── model/{base,meta}/          # Native .ubj models and list_*_xgb_model.qs
├── cv/{base,meta,outer,inner}/  # Fitting CV indices and separate nested CV indices
├── eval/{base,meta}/           # Internal CV fold evaluation tables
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

Keep the files referenced by `db_train_feat_merge_sptmpl.qs` to recreate the site split, `db_train_feat_split_sptmpl.qs` to refit training imputation, and `db_train_feat_sptmpl.qs` for model preparation and fitting. Preserve the withheld split and its observed outcomes for evaluation, and `list_train_feat_fits.qs` to apply the same imputation to withheld and grid rows. Keep `db_grid_feat_merge_sptmpl.qs` and its data to repeat grid imputation without merging again. Split and imputation stages write new `run_*/` directories and retain older runs; compare directories with the successfully written current manifests before treating them as superseded.

The `data_by_model/` directories are fitting intermediates and can be removed after the corresponding combined OOF dataset and manifest have been successfully written and checked. They must remain available while fitting combines the learner columns. Base grid predictions are an intermediate input to meta prediction; removing them after successful meta prediction means recomputing them for future meta runs. Final meta predictions remain the inputs to grid plots.

Spark prediction writes replace their destination datasets. Source extraction instead reuses raw cache files, and joins can leave older UUID-named files behind after a rerun. Training task records select the current files for each task, and source manifests retain completed tasks across versions. Grid TRI manifests select only the current run's reduced files. Consumers should use these manifests rather than every file beneath a join directory. Prune superseded joined files against the newly completed manifests; retain reusable HRRR/GEOS, TRI raw, and static caches unless recalculation is acceptable. Check replacement outputs and manifests before pruning legacy annual files. Legacy development directories such as `output/base/` and old animation scratch/preview files are separate from the current artifact layout.
