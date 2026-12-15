# Output artifacts

[Back to the project README](../README.md)

This guide describes files written beneath `output/`. Paths are relative to the repository root. See the [pipeline rules](../inst/rules/README.md) for producers and dependencies and the [script guide](../inst/scripts/README.md) for processing details.

## Artifact naming

Workflow data artifacts use this order:

```text
<representation>_<domain>_<role>[_<source-or-learner>][_<method>]_<extent>
```

- `domain`: `train` for monitoring-site data, including assessment sites; `grid` for prediction locations.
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
| Train and grid | `nlcd/nlcd_20180101_20181231.parquet` | 2018 land-cover predictors across configured radii |
| Train and grid | `nei/nei_20180101_20181231.parquet` | Values assigned to observation year 2018 from the 2017 inventory |
| Train and grid | `tri/raw/tri_2018_2018.parquet/` | Sedona TRI raw dataset for reporting year 2018, containing Parquet parts |
| Train and grid | `tri/join/*.parquet` | Reduced predictors across all configured sites and years, with `site_id` and `year` retained in each row |

NLCD and NEI date stamps identify inclusive calendar-year coverage (`YYYY0101_YYYY1231`), unlike the exclusive end of hourly batch stamps. NEI filenames use the observation year, not the carried-forward inventory year. TRI raw dataset names are supplied by `sedona_tri()` and use reporting-year endpoints; the scripts accept both dataset directories and single-file outputs. With `batch = 1L`, each raw dataset covers one year. Reduced TRI files have Sedona-generated names under `tri/join/` and can contain multiple years. Their manifests list the newly written files from the current run. Legacy TRI `tri_raw_*` and `tri_pca_*` outputs are not migrated into this layout by the scripts.

## Manifests and data files

A `db_*.parquet` file stores the data itself. Koppen-Geiger, ecoregions, gRoads, and population each declare one such file per domain; grid GMTED also declares a single Parquet file. These paths pass directly to the corresponding merge. A `db_*.qs` manifest stores Parquet paths as a vector or a named list of batch paths. Training observations and hourly/daily source covariates use batch names matching `chr_feat_stamp_tmpl` (240 hours); grid indices and hourly/daily source covariates use `chr_grid_stamp_tmpl` (24 hours). Annual manifests are flat vectors of file paths, independent of those hourly batch names. Training GMTED and the final merged datasets retain manifests of their generated paths. Consumers use `snakemake@input[[...]]` directly for Parquet outputs and `qs2::qs_read()` for path manifests.

`output/train/feat/tri/list_train_feat_tri_pca.qs` stores fitted `recipes` objects and their raw input columns, study years, and decay ranges. It is a declared training-rule output and required grid-rule input, rather than a Parquet path manifest. Keep it with the annual TRI scores so the grid uses the same transformation as training.

Prediction manifests sit alongside a `data/` subdirectory holding the combined predictions. Training also retains per-learner OOF datasets under `data_by_model/`, which Spark reads back when combining prediction columns. Model metadata retain `list_base_xgb_model` and `list_meta_xgb_model`, containing the fold index, ordered predictor names, outcome, learner stage, and passthrough selection. Native model files retain `rset_NNN_fold_NN.ubj`. Prediction columns retain `base_NNN` and `meta_NNN` in both training and grid datasets so saved models receive the expected features.

Base OOF and grid prediction datasets also carry the 16 selected covariates listed in the [script guide](../inst/scripts/README.md#covariate-passthrough). They are added to the existing prediction write rather than saved as a separate merged dataset. Meta fitting reads those columns alongside base predictions and coordinates. Meta passthrough defaults to `NULL`, so those raw covariates are not retained in the final meta prediction output.

CV artifacts use `list_<learner>_cv_idx` and `list_base_params_static`; evaluation artifacts use `dt_<learner>_xgb_eval`. Calendar metadata retain `*_init_*` names and downloads use `list_dl_*`. Hourly batching uses two sets of four objects under `output/init/`:

| Object | Training features | Grid |
| --- | --- | --- |
| Full hourly sequence | `chr_feat_index_tmpl.qs` | `chr_grid_index_tmpl.qs` |
| Hours grouped into batches | `list_feat_index_tmpl.qs` | `list_grid_index_tmpl.qs` |
| Start/end boundaries | `list_feat_stamp_tmpl.qs` | `list_grid_stamp_tmpl.qs` |
| Batch names | `chr_feat_stamp_tmpl.qs` | `chr_grid_stamp_tmpl.qs` |

The old shared `chr_init_index_tmpl.qs`, `list_init_index_tmpl.qs`, `list_init_stamp_tmpl.qs`, and `chr_init_stamp_tmpl.qs` are no longer produced or consumed by the current rules.

## Directory layout

```text
output/
├── init/                       # Shared calendar; separate feature/grid batches
├── download/                   # Download manifests; source files remain in input/
├── train/
│   ├── sites/                  # sf_train_sites_sp.qs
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
│   │   ├── aqs/                # aqs_<start>_<end>.parquet observations
│   │   ├── geos/               # raw/ data and join/<start>_<end>/
│   │   ├── hrrr/               # raw/ data and join/<start>_<end>/
│   │   ├── hms/                # HMS batches
│   │   ├── nlcd/               # Annual land-cover predictors
│   │   ├── nei/                # County totals by observation year
│   │   ├── tri/                # raw/, join/ PCA scores, list_train_feat_tri_pca.qs
│   │   ├── gmted/              # Statistic/buffer cache files and join/ data
│   │   ├── spacetime/          # Derived hourly spacetime data
│   │   └── merge/              # Joined training Parquet data by 240-hour batch
│   └── pred/
│       ├── base/oof/           # Manifest, data/, and data_by_model/
│       └── meta/oof/           # Manifest, data/, and data_by_model/
├── grid/
│   ├── sites/                  # sf_grid_sites_sp.qs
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
│   │   ├── geos/               # raw/ data and join/<start>_<end>/
│   │   ├── hrrr/               # raw/ data and join/<start>_<end>/
│   │   ├── hms/                # HMS batches
│   │   ├── nlcd/               # Annual predictors matching training columns
│   │   ├── nei/                # County totals by observation year
│   │   ├── tri/                # raw/ and join/ PCA scores across sites and years
│   │   ├── gmted/              # Statistic/buffer cache files
│   │   ├── spacetime/          # Derived hourly spacetime data
│   │   └── merge/              # Joined grid Parquet data by 24-hour batch
│   └── pred/
│       ├── base/mean/          # db_grid_pred_base_mean_sptmpl.qs and data/
│       └── meta/mean/          # db_grid_pred_meta_mean_sptmpl.qs and data/
├── model/{base,meta}/          # Native .ubj models and list_*_xgb_model.qs
├── cv/{base,meta}/             # CV indices; shared parameters in cv/base/
├── eval/{base,meta}/           # Evaluation tables
└── plots/                      # Four PNGs and two GIFs declared by g01_plot.smk
```

## Tracking and referenced data

Only this README is tracked under `output/`; generated data and plots remain ignored by [.gitignore](../.gitignore). A QS path manifest does not contain the Parquet data itself. Its referenced files must remain available to downstream rules.

Snakemake does not inspect paths stored inside a QS manifest. If referenced Parquet files are removed while the manifest remains, the producer may still appear up to date. Explicitly force the affected producer with `--forcerun <rule>` or remove its manifest as part of a planned rebuild, then check a dry run before dispatch. For example, rebuilding grid GEOS joins requires scheduling `prepare_grid_feat_geos` as well as clearing the affected stale join caches.

Scheduling a rule does not bypass its internal cache checks. Grid GEOS and HRRR reuse any nonempty join batch directory without validating its schema or completeness. Their raw files can be retained for a join-only rebuild when sites, source data, and extraction settings are unchanged. Changes to sites, radii, variables, or source contents require reviewing the relevant caches even when their filenames still match. NLCD checks column alignment, but this does not validate cached values against changed sites or rasters. TRI reruns reuse raw extraction caches; training refits PCA and grid processing reapplies the saved recipes, with both writing new reduced files under `tri/join/`.

There is currently no shared site/time coverage index or automatic backfill for new sites. Extending the configured temporal range can introduce AQS sites absent from previously cached periods, even when the producer rule runs again. Existing filenames and manifests do not prove that all requested sites and times are covered. Extending the range can also change AQS POC selection and the fitted TRI PCA recipes, so review observation caches, reduced scores, and downstream products as well as raw covariates.

For all six plot filenames and the animation periods, see [evaluation and plots](../inst/scripts/README.md#evaluation-and-plots). The default launcher serializes the five plotting rules with a shared `plot_slot` resource.

## Retention and cleanup

Compare completed manifests with their referenced files after the producing jobs finish. A missing manifest during a run does not establish that its Parquet files are unused: grid GEOS/HRRR can reuse finished join batches even before their final manifest has been written. Keep the current feature datasets, native boosters, model metadata, and TRI recipes needed by downstream jobs.

The `data_by_model/` directories are fitting intermediates and can be removed after the corresponding combined OOF dataset and manifest have been successfully written and checked. They must remain available while fitting combines the learner columns. Base grid predictions are an intermediate input to meta prediction; removing them after successful meta prediction means recomputing them for future meta runs. Final meta predictions remain the inputs to grid plots.

Spark prediction writes replace their destination datasets. Source extraction instead reuses raw cache files, and joins can leave older UUID-named files behind after a rerun. TRI reduced-output writers append new files and record only those new paths in their replacement manifests; downstream consumers should use those manifests rather than every file under `tri/join/`. Prune superseded joined files against the newly completed manifests; retain reusable HRRR/GEOS, TRI raw, and static caches unless recalculation is acceptable. Check replacement outputs and manifests before pruning legacy annual files. Legacy development directories such as `output/base/` and old animation scratch/preview files are separate from the current artifact layout.
