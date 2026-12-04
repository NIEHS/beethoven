# Building an Extensible, rEproducible, Test-driven, Harmonized, Open-source, Versioned, ENsemble model for air quality <a href="https://niehs.github.io/beethoven"><img align="right" src="man/figures/beethoven-logo.png" width="168px" alt="two hexagons with distributed tan, orange, and teal with geometric symbols placed. Two hexagons are diagonally placed from the top left to the bottom right" /><a>
 
 [![Project Status: WIP – Initial development is in progress, but there has not yet been a stable, usable release suitable for the public.](https://www.repostatus.org/badges/latest/wip.svg)](https://www.repostatus.org/#wip)
[![Package version](https://img.shields.io/badge/dynamic/regex?url=https%3A%2F%2Fraw.githubusercontent.com%2FNIEHS%2Fbeethoven%2FHEAD%2FDESCRIPTION&search=Version%3A%5Cs%2B%28%5CS%2B%29&replace=%241&label=version&color=blue)](https://github.com/NIEHS/beethoven)
[![R-CMD-check](https://github.com/NIEHS/beethoven/actions/workflows/check-standard.yaml/badge.svg)](https://github.com/NIEHS/beethoven/actions/workflows/check-standard.yaml)
[![lint](https://github.com/NIEHS/beethoven/actions/workflows/lint.yaml/badge.svg)](https://github.com/NIEHS/beethoven/actions/workflows/lint.yaml)
[![cov](https://NIEHS.github.io/beethoven/badges/coverage.svg)](https://github.com/NIEHS/beethoven/actions/workflows/test-coverage.yaml)

Group Project for the Spatiotemporal Exposures and Toxicology group with help from friends :smiley: :cowboy_hat_face: :earth_americas: 

> [!WARNING]
> **Breaking changes are in progress. Do not use this branch to build `beethoven`.**
> The Snakemake pipeline and directory structure are undergoing breaking changes. This branch remains under development and is not ready for installation or production pipeline execution.

<p>
</p>

## Workflow

`beethoven` develops an ensemble air quality modeling workflow: download source data, calculate covariates at monitoring sites and prediction locations, fit base and meta learners, and generate predictions.

The root `Snakefile` loads `config/config.yaml` and the rules in `inst/rules/`; the current rules dispatch R scripts from `inst/scripts/` through the named `beethoven` Conda environment.

The download tier retrieves AQS, GEOS-CF, HRRR, HMS, GMTED, Koppen-Geiger, ecoregions, gRoads, and population data. The calculation tiers use the active GEOS-CF and HRRR variables selected in their scripts, daily HMS smoke polygons, all five static sources, and derived spacetime covariates. Training uses QC-filtered hourly AQS observations; prediction uses H3 cell centers. The `amadeusdb` package performs SedonaDB extraction and joins, writing Parquet datasets with paths saved in `.qs` manifests. HRRR and static extraction use `amadeus` and write their results with `arrow`; four static sources pass a single Parquet path directly between rules. The modelling tier fits Spark XGBoost base and meta learners, saves native fold models, and generates out-of-fold training predictions. The prediction tier reloads those models and averages fold predictions within each learner at grid sites.

<p align="center">
  <img src="man/figures/pipeline_dag.svg" alt="Beethoven pipeline DAG" width="750">
</p>

## Directory structure

The project combines R package functions with Snakemake rules and stage-specific scripts. The compact outline shows the current workflow files and main package directories. Pipeline configuration, rules, scripts, and containers are excluded from the built R package by `.Rbuildignore`; run the workflow from a repository checkout.

```text
beethoven/
├── Snakefile                        # Configuration and rule includes
├── run.sh                           # SLURM, Apptainer, and Conda launcher
├── .github/
│   └── workflows/
├── R/                               # Functions
├── config/
│   └── config.yaml                  # Dates, paths, grid resolution
├── inst/
│   ├── conda/
│   │   ├── beethoven.yml            # Pinned direct Conda dependencies
│   │   └── requirements.txt         # Exact Conda builds and R package inventory
│   ├── devel/                       # Spark development examples
│   ├── rules/
│   │   ├── a01_initiate.smk         # Initialize calendar and shared time batches
│   │   ├── b01_download.smk         # Download hourly, daily, and static sources
│   │   ├── c01_calculate.smk        # Calculate monitoring-site covariates
│   │   ├── d01_model.smk            # Spatial CV and Spark models
│   │   ├── e01_grid.smk             # Prepare grid and covariates
│   │   └── f01_predict.smk          # Predict with base and meta learners
│   └── scripts/
│       ├── a01_calendar.R           # Generate dates, years, and date chunks
│       ├── a02_batch.R              # Generate UTC hourly batches and boundaries
│       ├── b01_aqs.R                # Download hourly AQS observations
│       ├── b02_geos.R               # Download hourly GEOS-CF collections
│       ├── b03_hrrr.R               # Download hourly HRRR f00/f01 surface files
│       ├── b10_hms.R                # Download daily HMS smoke polygons
│       ├── b30_gmted.R              # Download seven GMTED elevation statistics
│       ├── b31_koppengeiger.R       # Download Koppen-Geiger climate classes
│       ├── b32_ecoregions.R         # Download EPA Level III ecoregion shapefiles
│       ├── b33_groads.R             # Download Americas roads geodatabase
│       ├── b34_population.R         # Download 2020 population-density GeoTIFF
│       ├── c01_aqs.R                # Prepare hourly monitoring-site observations
│       ├── c02_geos.R               # Extract and join GEOS-CF Parquet batches
│       ├── c03_hrrr.R               # Extract and join HRRR variables by time batch
│       ├── c10_hms.R                # Write daily HMS Parquet batches
│       ├── c30_gmted.R              # Extract GMTED statistics across buffers
│       ├── c31_koppengeiger.R       # Calculate spatial climate-class covariates
│       ├── c32_ecoregions.R         # Calculate spatial ecoregion covariates
│       ├── c33_groads.R             # Calculate and merge roads covariates by buffer
│       ├── c34_population.R         # Calculate and merge population by buffer
│       ├── c40_spacetime.R          # Derive monitoring-site spacetime covariates
│       ├── c99_merge.R              # Merge features to Parquet
│       ├── d01_cvbase.R             # Generate base spatial CV indices
│       ├── d02_base.R               # Fit Spark XGBoost base learners
│       ├── d03_cvmeta.R             # Generate meta spatial CV indices
│       ├── d04_meta.R               # Fit Spark XGBoost meta learners
│       ├── e01_grid.R               # Sample CONUS H3 sites and write index batches
│       ├── e02_geos.R               # Extract and join grid GEOS-CF Parquet batches
│       ├── e03_hrrr.R               # Extract and join grid HRRR variables
│       ├── e10_hms.R                # Extract daily grid HMS covariates
│       ├── e30_gmted.R              # Extract grid elevation statistics by buffer
│       ├── e31_koppengeiger.R       # Calculate grid climate-class covariates
│       ├── e32_ecoregions.R         # Calculate grid ecoregion covariates
│       ├── e33_groads.R             # Calculate grid roads covariates by buffer
│       ├── e34_population.R         # Calculate grid population by buffer
│       ├── e40_spacetime.R          # Derive grid spacetime covariates
│       ├── e99_merge.R              # Merge grid covariates to Parquet
│       ├── f01_base.R               # Predict saved base models at grid sites
│       ├── f02_meta.R               # Predict saved meta models at grid sites
│       ├── g01_eval.R               # Evaluate and plot training OOF predictions
│       ├── g02_map.R                # Map grid predictions
│       └── g03_time.R               # Plot prediction time series
├── man/                             # Function documentation (generated by roxygen2)
├── tests/
│   ├── testdata/                    # Fixture test data
│   └── testthat/                    # Unit and integration tests
└── vignettes/                       # Educational material and tutorials
```

## Naming and output policy

Script letters identify workflow tiers: `a` initialization, `b` downloads, `c` monitoring-site calculations, `d` modelling, `e` grid preparation, and `f` prediction. The `g` scripts provide evaluation and plots and are run separately from the current Snakemake rules. Within the `b`, `c`, and `e` tiers, numeric ranges group scripts as follows:

| Script numbers | Group | Examples |
| --- | --- | --- |
| `00–09` | Hourly data and hourly index preparation | `b01_aqs.R`, `c02_geos.R`, `c03_hrrr.R`, `e01_grid.R` |
| `10–19` | Daily data | `b10_hms.R`, `c10_hms.R`, `e10_hms.R` |
| `20–29` | Annual data | Planned: NLCD (`20`), NEI (`21`), and TRI (`22`). |
| `30–39` | Static data | `b30_gmted.R`, `b31_koppengeiger.R`, `b32_ecoregions.R`, `b33_groads.R`, `b34_population.R` |
| `40–49` | Derived covariates | `c40_spacetime.R`, `e40_spacetime.R` |
| `99` | Merge | `c99_merge.R`, `e99_merge.R` |

Keep each source's number consistent across tiers where it is used: GEOS is `02`, HRRR is `03`, HMS is `10`, GMTED through population use `30–34`, and spacetime is `40`. The planned annual tier will expand NLCD and NEI to yearly values and include annual TRI data; annual rules are not yet implemented. Population currently uses a fixed 2020 snapshot in the static tier. Derived covariates are calculated from locations, dates, or other inputs and can vary over time. The spacetime scripts produce hourly data and therefore enter the hourly merge inputs. The numeric groups do not change the sequential numbering of initialization, modelling, or prediction scripts. Snakemake sections use labelled dashed comment separators padded to 88 characters.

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

Static covariate artifacts use `_sp`: `db_train_feat_<source>_sp` and `db_grid_feat_<source>_sp`, with corresponding `df_`, `dt_`, or `list_` names for in-memory data and collections. The fixed 2020 population snapshot is spatial under this convention. The combined datasets retain `_sptmpl` because their rows represent site-time observations or prediction locations, with static values repeated across matching times. GMTED's internal cache files retain the shorter `gmted_<code>_<radius>.parquet` names; its manifest and rule keys use the full convention.

A `db_*.parquet` file stores the data itself. Koppen-Geiger, ecoregions, gRoads, and population each declare one such file per domain and pass its path directly to the corresponding merge. A `db_*.qs` manifest stores Parquet paths as a vector or a named list of batch paths. AQS observations, grid indices, and hourly/daily source covariates use batch names matching `chr_init_stamp_tmpl`; GMTED and the final merged datasets retain manifests of their generated paths. Consumers use `snakemake@input[[...]]` directly for Parquet outputs and `qs2::qs_read()` for path manifests.

Prediction manifests sit alongside a `data/` subdirectory holding the combined predictions. Training also retains per-learner OOF datasets under `data_by_model/`, which Spark reads back when combining prediction columns. Model metadata retain `list_base_xgb_model` and `list_meta_xgb_model`, containing the fold index, ordered predictor names, outcome, and learner stage. Native model files retain `rset_NNN_fold_NN.ubj`. Prediction columns retain `base_NNN` and `meta_NNN` in both training and grid datasets so saved models receive the expected features.

CV artifacts use `list_<learner>_cv_idx` and `list_base_params_static`; evaluation artifacts use `dt_<learner>_xgb_eval`. Initialization and download metadata retain their `*_init_*` and `list_dl_*` names because they are shared across domains.

```text
output/
├── init/                       # Calendar dates, years, hourly batches, and boundaries
├── download/                   # Download manifests; source files remain in input/
├── train/
│   ├── sites/                  # sf_train_sites_sp.qs
│   ├── feat/                   # Spatiotemporal manifests and spatial source files
│   │   ├── db_train_obs_aqs_sptmpl.qs
│   │   ├── db_train_feat_gmted_sp.qs
│   │   ├── db_train_feat_koppengeiger_sp.parquet
│   │   ├── db_train_feat_ecoregions_sp.parquet
│   │   ├── db_train_feat_groads_sp.parquet
│   │   ├── db_train_feat_population_sp.parquet
│   │   ├── aqs/                # aqs_<start>_<end>.parquet observations
│   │   ├── geos/               # raw/ data and join/<start>_<end>/
│   │   ├── hrrr/               # raw/ data and join/<start>_<end>/
│   │   ├── hms/                # HMS batches
│   │   ├── gmted/              # Statistic/buffer cache files and join/ data
│   │   ├── spacetime/          # Derived hourly spacetime data
│   │   └── merge/              # Joined training Parquet data by time batch
│   └── pred/
│       ├── base/oof/           # Manifest, data/, and data_by_model/
│       └── meta/oof/           # Manifest, data/, and data_by_model/
├── grid/
│   ├── sites/                  # sf_grid_sites_sp.qs
│   ├── index/                  # db_grid_index_sptmpl.qs and index_<start>_<end>.parquet
│   ├── feat/                   # Spatiotemporal manifests and spatial source files
│   │   ├── db_grid_feat_gmted_sp.qs
│   │   ├── db_grid_feat_koppengeiger_sp.parquet
│   │   ├── db_grid_feat_ecoregions_sp.parquet
│   │   ├── db_grid_feat_groads_sp.parquet
│   │   ├── db_grid_feat_population_sp.parquet
│   │   ├── geos/               # raw/ data and join/<start>_<end>/
│   │   ├── hrrr/               # raw/ data and join/<start>_<end>/
│   │   ├── hms/                # HMS batches
│   │   ├── gmted/              # Statistic/buffer cache files and join/ data
│   │   ├── spacetime/          # Derived hourly spacetime data
│   │   └── merge/              # Joined grid Parquet data by time batch
│   └── pred/
│       ├── base/mean/          # db_grid_pred_base_mean_sptmpl.qs and data/
│       └── meta/mean/          # db_grid_pred_meta_mean_sptmpl.qs and data/
├── model/{base,meta}/          # Native .ubj models and list_*_xgb_model.qs
├── cv/{base,meta}/             # CV indices; shared parameters in cv/base/
├── eval/{base,meta}/           # Evaluation tables
└── plots/                     # Outputs from the standalone g scripts
```

Use `prepare_<domain>_<role>[_<source>]` for data-preparation rules, `prepare_<learner>_cv` for CV, `fit_<learner>` for fitting, and `predict_grid_<learner>` for grid prediction. The script prefixes `a` through `f` continue to identify workflow stages. The workspace `devel.R` contains interactive development checks and is not a pipeline stage. Archived workflows and standalone historical experiments are outside this naming policy.

## Pipeline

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
| grid | `e` | `prepare_grid_feat_gmted` | `output/grid/feat/db_grid_feat_gmted_sp.qs`, referencing joined spatial data under `gmted/join/`. |
| grid | `e` | `prepare_grid_feat_koppengeiger`, `prepare_grid_feat_ecoregions`, `prepare_grid_feat_groads`, `prepare_grid_feat_population` | One `db_grid_feat_<source>_sp.parquet` file per source under `output/grid/feat/`. |
| grid | `e` | `prepare_grid_feat_spacetime` | Derived hourly covariates under `output/grid/feat/spacetime/` and their path manifest. |
| grid | `e` | `prepare_grid_feat` | `output/grid/feat/db_grid_feat_sptmpl.qs`, referencing `output/grid/feat/merge/`. |
| predict | `f` | `predict_grid_base` | `output/grid/pred/base/mean/db_grid_pred_base_mean_sptmpl.qs`. |
| predict | `f` | `predict_grid_meta` | `output/grid/pred/meta/mean/db_grid_pred_meta_mean_sptmpl.qs`. |

`initiate_calendar` supplies dates, years, and date chunks to the download rules. `initiate_batch` expands those dates to UTC hours and groups them using `int_config_batchhours`. It writes the full hourly index (`chr_init_index_tmpl`), grouped hours (`list_init_index_tmpl`), start/end boundaries (`list_init_stamp_tmpl`), and batch names (`chr_init_stamp_tmpl`). Batch names use `YYYYMMDDHHMM_YYYYMMDDHHMM`; the start is inclusive and the end is exclusive. The final batch can be shorter. AQS observations, grid indices, covariate extraction, and final merges share these batch definitions.

AQS preparation declares and reads all nine download manifests, so it waits for the four hourly/daily sources and all five static downloads before producing the training sites. Non-AQS download manifests are marked `ancient()` in this rule to ignore their timestamps as rerun triggers. Training covariate rules depend on the resulting sites; grid preparation follows meta-model fitting. Static download rules also depend on the initialized dates, although their scripts use fixed source selections.

`c01_aqs.R` reads hourly observations in GMT through `amadeus::process_aqs()` and converts the timestamps to UTC. It downloads and caches the EPA method and qualifier lookup tables under the AQS input directory. Its QC filters require complete site/time/POC identifiers, finite measurements, `Micrograms/cubic meter (LC)` units, FRM/FEM method types, and values within the continuous method's published measurement range. Unknown method limits or qualifiers and most quality-assurance qualifiers are marked for review; null-data qualifiers and other failed checks are excluded. Only rows marked `keep` enter training. The QA qualifiers `V`, `1V`, and `VB` are exempt from the review filter.

Among QC-passing rows, the script selects one parameter occurrence code (POC) per site across the full study period, preferring the most distinct observed hours and breaking ties with the lowest POC. Hours available only from other POCs are discarded. Exact duplicate output rows are removed before checking for unique site-time observations and deriving monitoring locations. Each observation batch is saved beneath `output/train/feat/aqs/`, with paths in `output/train/feat/db_train_obs_aqs_sptmpl.qs`. Existing batch files are reused, so regenerate them after changing QC or POC selection and rerun the affected downstream stages.

The static download scripts use the following selections and subdirectories beneath `chr_config_dir`:

| Script | Source selection | Subdirectory | Extracted format |
| --- | --- | --- | --- |
| `b30_gmted.R` | Seven statistics at `7.5 arc-seconds` | `gmted/` | Arc/Info grids in `*_grd` directories |
| `b31_koppengeiger.R` | `Present`, `0.0083` degrees | `koppengeiger/` | GeoTIFF rasters |
| `b32_ecoregions.R` | EPA Level III US ecoregions | `ecoregions/` | Shapefiles |
| `b33_groads.R` | `Americas`, `Geodatabase` | `groads/` | `.gdb` geodatabase |
| `b34_population.R` | 2020 population density, `30 second`, `GeoTIFF` | `population/` | GeoTIFF raster |

All five scripts retain their ZIP archives (`remove_zip = FALSE`), extract the downloaded data, and save download summaries as `output/download/list_dl_<source>.qs` with `hash = FALSE`. The `amadeus` downloaders place archives in each source's `zip_files/` directory and extracted data in `data_files/`. GEOS-CF, gRoads, and population read their NASA Earthdata token from `input/.hidden/chr_nasa_earthdata_token.txt`, relative to the repository working directory.

The `c30_gmted.R` through `c34_population.R` scripts calculate static covariates at the monitoring sites. Their outputs enter the `static` list in `c99_merge.R`, matching observations by `site_id`.

| Script | Calculation | Rule output under `output/train/feat/` |
| --- | --- | --- |
| `c30_gmted.R` | Seven elevation statistics at each configured buffer radius | `db_train_feat_gmted_sp.qs` |
| `c31_koppengeiger.R` | Climate-class indicators at site locations | `db_train_feat_koppengeiger_sp.parquet` |
| `c32_ecoregions.R` | Ecoregion covariates at site locations | `db_train_feat_ecoregions_sp.parquet` |
| `c33_groads.R` | Roads covariates at each configured buffer radius | `db_train_feat_groads_sp.parquet` |
| `c34_population.R` | Population density from the fixed 2020 raster at each configured buffer radius | `db_train_feat_population_sp.parquet` |

GMTED writes a cache file for each statistic/radius combination, reuses existing files, and joins the selected files by `site_id` into `output/train/feat/gmted/join/`. gRoads and population combine their radius-specific tables with `beethoven::reduce_merge()` using `all.x = TRUE` and `all.y = TRUE`. Koppen-Geiger, ecoregions, and gRoads remove the descriptive metadata column before saving. The four single-file writers use their declared `snakemake@output` paths and do not create additional `.qs` manifests.

The `e30_gmted.R` through `e34_population.R` scripts calculate the same static sources at H3 center points, using the configured buffer radii where applicable. Their `db_grid_feat_<source>_sp` outputs feed the `static` list in `e99_merge.R`. GMTED uses a path manifest; the other four sources pass their Parquet paths directly.

`b02_geos.R` downloads GEOS-CF into `<chr_config_dir>/geos/<collection>/`. Both extraction scripts read those same collection directories, which contain `.nc4` files directly, without a `data_files` subdirectory. Filenames follow `GEOS-CF.v01.rpl.<collection>.<YYYYMMDD>_<HHMM>z.nc4`; the hourly-average collections use timestamps from `0030` through `2330`.

Training and grid extraction currently retain the same GEOS-CF variables:

| Collection | Active variables |
| --- | --- |
| `aqc_tavg_1hr_g1440x721_v1` | `CO`, `NO2` |
| `chm_tavg_1hr_g1440x721_v1` | `PM25_RH35_GCC` |

This selection retains total PM2.5 and two combustion-related gases. The active variable lists live in `c02_geos.R` and `e02_geos.R`; keep them aligned when changing the feature set. Downloads retrieve the complete files for both collections.

Both GEOS extraction scripts iterate over the initialized time batches. Each variable is extracted with `radius = 0` into `output/<domain>/feat/geos/raw/`, then `join_variables()` combines the active variables by `site_id`, `time`, and `level` under `geos/join/<start>_<end>/`. Each source manifest stores the joined paths by batch name. Extraction receives the batch's date range and hourly batch length; source collection directories and files remain required when reusing extraction caches.

GEOS and HMS scripts in both domains load the Conda environment's `libgdal.so.39` before extraction. HMS derives the unique dates in each hourly batch and extracts daily smoke covariates for that date range. Both feature merges pass GEOS, HRRR, and derived spacetime covariates as hourly data, HMS as daily data, and all five static sources to `amadeusdb::join_covariates()`. Rules declare the four single-file static Parquet outputs directly. For datasets handed off through `.qs` manifests, the referenced batch Parquet files remain script-managed outputs; native model files are also written without separate output declarations.

The HRRR download rule calls `b03_hrrr.R` for CONUS `2d surface` files, covering all 24 hourly cycles and forecast hours `f00` and `f01`. Files are saved beneath `<chr_config_dir>/hrrr/conus/`. Both `c03_hrrr.R` and `e03_hrrr.R` currently extract 2-meter air temperature from `f00` and one-hour total precipitation from `f01`, using `radius = 0`; other candidate variables remain commented in the scripts. They pass full metadata `layer_name` strings to `process_hrrr()` and set `GDAL_DATA` and `GRIB_RESOURCE_DIR` to the named Conda environment's GDAL data directory.

HRRR extraction writes one cache file per variable and initialized time batch under `output/<domain>/feat/hrrr/raw/`, reusing existing files. Source dates are shifted by the forecast lead so the first valid `f01` hour can read the preceding day's cycle; extracted rows are then restricted to the batch's UTC hours. Each script joins the active variable files by `site_id` and `time` under `hrrr/join/<start>_<end>/` and saves a named list of batch paths.

The spacetime scripts use the full configured date range as a fixed trend reference for every batch. They calculate all hours of the dates covered by each batch and reuse existing Parquet files. The training and grid merges select matching source-manifest entries by batch name, use observations or grid indices as their respective inputs, and write to `output/<domain>/feat/merge/<start>_<end>/`. Both pass `prefix = FALSE` and `na_omit = FALSE`, then flatten the returned paths into a final dataset manifest.

Grid development now uses a CONUS sample in place of the North Carolina county example bundled with `sf`. The first CONUS run is still in progress; grid preparation and downstream prediction have not yet been validated end to end for this sample.

`e01_grid.R` retrieves 2025 Census cartographic state boundaries with `tigris::states(cb = TRUE, resolution = "500k", year = 2025)`, retains the contiguous 48 states and District of Columbia, and validates and unions their geometry in WGS84 (EPSG:4326). The resulting generalized boundary is cached as `<chr_config_dir>/conus/sf_conus.gpkg` and reused on subsequent runs.

The script generates all H3 cell IDs within that boundary at `int_grid_res` (currently resolution 8), removes duplicate and missing IDs, and samples up to 100,000 cells without replacement using the fixed R seed `20260904`. The sample size and seed are currently set in the script. Sampling occurs after `polygon_to_cells()` and before conversion to `sf` center points and hourly expansion. It reduces downstream processing but does not shorten the initial CONUS H3 enumeration.

The sampled centers retain EPSG:4326 coordinates and their H3 IDs as `site_id`. They are saved as `output/grid/sites/sf_grid_sites_sp.qs` and expanded across each initialized hourly batch, writing `index_<start>_<end>.parquet` files and the `db_grid_index_sptmpl.qs` manifest under `output/grid/index/`. The same sampled sites are reused across all time batches. Grid preparation declares and reads the meta-model metadata, although grid construction does not use its contents; this dependency places grid preparation after meta-model fitting.

Changes to the boundary, resolution, or sampled sites require regenerating the contents of `output/grid/sites/`, `index/`, `feat/`, and `pred/`. This includes cached Parquet data as well as `.qs` manifests, because extraction scripts reuse existing cache files. Downloaded source data, training outputs, and fitted models can be retained when only prediction locations change.

## Spark modelling

`d01_cvbase.R` loads the merged training-data paths and inspects the Parquet schema through SedonaDB. It sets `Sample_Measurement` as the outcome and excludes the outcome, `site_id`, `time`, and `level` from predictors.

Both CV scripts project monitoring locations to CRS 5070 and use five spatial folds, square 100,000-meter cells, and a 50,000-meter buffer. Model and CV workload is controlled by `int_base_iter` and `int_meta_iter` in `config/config.yaml`; adjust these for integration testing or larger runs. The saved indices contain analysis and assessment `site_id` values by repeat and fold; Spark selects all available times for those sites.

`d02_base.R` samples a hyperparameter grid covering depth, minimum child weight, learning rate, boosting rounds, row/column sampling, and L2 regularization. It passes one parameter row per learner and reuses the first saved base CV partition for every sampled parameter set. Thus the base prediction columns represent different parameter sets evaluated on the same folds. `d04_meta.R` uses the saved meta CV partitions and the helper's default parameters, with boosting rounds supplied through `XGB_NUM_ROUND`. The estimator seed does not set R's seed for parameter sampling or spatial CV generation.

The fitting and prediction scripts source `R/spark.R`. `fit_xgb_spark()` fits one model per supplied learner and fold, saves its native booster under `output/model/<learner>/`, and predicts assessment sites. It materializes fold predictions before releasing fold caches, stacks predictions within each learner, and writes a per-learner dataset under `data_by_model/`. Those datasets are read back and joined by `site_id` and `time` into the combined OOF dataset under `data/`. The metadata identifies learners using the `rset` field. Base OOF columns, together with `lon` and `lat`, are the meta-learner predictors. The returned list contains prediction paths, metrics, and model metadata, saved separately by the scripts.

`predict_xgb_spark()` reloads the native fold models and assembles predictors in the saved order. It averages fold predictions within each learner, retaining one `base_NNN` or `meta_NNN` column per learner. Base grid predictions feed the meta grid prediction step. Feature assembly uses dense vectors to preserve explicit zeros. Grid prediction does not require the outcome column and ignores the optional fitting row limit.

All four fitting/prediction scripts read `input/.hidden/chr_spark_local.txt` and `input/.hidden/chr_spark_home.txt` to connect to an existing Spark cluster; `run.sh` does not start it. `XGBOOST_JARS`, when set, supplies JAR paths; otherwise Spark requests `XGBOOST_MAVEN_PACKAGE`.

| Spark setting | Current value or default | Use |
| --- | --- | --- |
| `SPARK_CORES_MAX` | `64` by default and in both fitting scripts | Maximum cores requested for the Spark application. |
| `SPARK_EXECUTOR_CORES` | `2` | Executor cores, read by the shared helper. |
| `SPARK_EXECUTOR_MEMORY` | `2g` by default; both fitting scripts set `4g` | Memory per executor. |
| `SPARK_SHUFFLE_PARTITIONS` | `32` by default; both fitting scripts set `128` | Spark SQL shuffle partitions. |
| `XGB_NUM_WORKERS` | Maximum cores divided by executor cores, rounded down, with a minimum of 1; both fitting scripts set `32` | XGBoost workers. |
| `XGB_NTHREAD` | Executor cores (`2` by default) | Threads per XGBoost worker; also sets `spark.task.cpus`. |
| `XGBOOST_MAVEN_PACKAGE` | `ml.dmlc:xgboost4j-spark_2.13:3.4.0` | Package requested when `XGBOOST_JARS` is unset. |
| `XGB_NUM_ROUND` | Helper default `50`; meta script sets `100` | Boosting rounds per fold fit when no parameter grid is supplied. Base fitting uses each sampled `params$num_round` value. |
| `XGB_SEED` | `20260904` | XGBoost estimator seed; it does not control R parameter sampling or spatial CV generation. |
| `XGB_MAX_ROWS` | `0` | Optional SQL row limit; zero uses all rows. |

Both prediction scripts currently set `SPARK_CORES_MAX = 128` and `SPARK_EXECUTOR_MEMORY = "8g"`; these differ from the fitting settings above.

`spark_environment()` reads the settings into a list used explicitly by `fit_xgb_spark()`. Worker and thread overrides are applied to the estimator. Validation requires executor cores not to exceed maximum cores, threads per worker not to exceed executor cores, and workers times threads not to exceed maximum cores. Models use CPU histogram training (`hist`), objective `reg:squarederror`, and evaluation metric `rmse`. An explicit `params` data frame must have one row per learner and the columns `num_round`, `max_depth`, `eta`, `min_child_weight`, `subsample`, `colsample_bytree`, and `lambda`; it is checked before Spark connects. Without it, the helper uses depth 8, learning rate 0.1, minimum child weight 1, row/column sampling fractions 0.8, L2 regularization 1, and the configured boosting rounds. The stored `normalize` and `metric` fields in the common parameter list are not passed into this helper.

## Configuration and execution

Use [config/config.yaml](config/config.yaml) as the source of truth for run configuration and workload sizing.

| Setting | Current value | Use |
| --- | --- | --- |
| `chr_config_daterange` | `2018-01-01` through `2019-12-31` | Inclusive dates for downloading and processing data. |
| `chr_config_dir` | `beethoven/beethoven/input/` | Shared source-data and boundary-cache root, resolved relative to `$HOME` by the rules. GEOS extraction reads its collection subdirectories beneath this root; the CONUS boundary is cached under `conus/`. |
| `int_config_batchhours` | `240` | Consecutive UTC hours per shared time batch, with an inclusive start and exclusive end. |
| `int_config_radii` | `1000`, `5000`, `10000` | Buffer radii in meters used by training and grid GMTED, gRoads, and population calculations. HMS calculation explicitly passes `radius = 0`. |
| `int_grid_res` | `8` | H3 resolution used to generate CONUS cells before development sampling. |

`run.sh` enables both `--use-apptainer` and `--use-conda`. All current script rules declare the named Conda environment `beethoven`; none selects a container image.

Package installation and workflow execution have different dependency scopes. `DESCRIPTION` declares the R package dependencies, optional backends, and testing/documentation tools. The repository workflow additionally uses `amadeusdb`, `sedonadb`, `arrow`, `qs2`, `mirai`, `h3jsr`, `tigris`, `rsample`, `spatialsample`, and `lubridate`; the standalone plot scripts also use `FNN`, `ggplot2`, `tidyr`, and `ragg`. Some of these currently appear in `DESCRIPTION`, but installing the package's declared dependencies alone does not provision the complete workflow. Maintain the workflow environment when changing package dependency declarations. Spark fitting also requires Spark, Java, and compatible XGBoost4J-Spark JARs.

The Conda rules name an existing environment rather than a YAML file for automatic creation. [inst/conda/beethoven.yml](inst/conda/beethoven.yml) pins direct dependency versions and builds from the installed `linux-64` environment as of December 2, 2026: R 4.6.1, Python 3.15.0, OpenJDK 17.0.18, GDAL 3.13.3, GEOS 3.14.1, PROJ 9.9.0, and the build tools. The GDAL plugins include NetCDF, HDF4, HDF5, and GRIB; HRRR requires GRIB support. The YAML also isolates the environment's R library through `R_LIBS`, `R_LIBS_USER`, and `R_LIBS_SITE`.

[inst/conda/requirements.txt](inst/conda/requirements.txt) records all 158 installed Conda packages as exact archive URLs with MD5 hashes, plus a commented inventory of 275 R packages and three Conda-managed Python distributions. This is an installed-environment snapshot, not a list of the latest releases. To recreate the Conda packages in a separate environment from the repository root:

```bash
conda create -n beethoven-restored --file inst/conda/requirements.txt
conda env config vars set -n beethoven-restored R_LIBS="" R_LIBS_USER=NULL R_LIBS_SITE=NULL
conda activate beethoven-restored
```

Conda ignores the commented R inventory; the 261 R packages not bundled with `r-base` need separate installation. The recorded versions include `amadeus` 2.1.3 at revision `282c90d92fa8ce3cd3bb59a2ea03b6846ff32c9b`, `amadeusdb` 0.0.11 at revision `59f94f143910cfc055eb99be169f479f262a9d51`, `sedonadb` 0.4.1.9000, `arrow` 25.0.1, `duckdb` 2.0.0, `mirai` 2.7.3, and `sparklyr` 1.9.6. Use each recorded Git revision, including any source subdirectory, instead of its mutable branch name. The snapshot includes development tools as well as pipeline dependencies; the external Spark installation and Snakemake launcher are outside its scope.

Two restoration limitations remain in the installed environment: `infer` requires the absent `patchwork` package, and installed `beethoven` 0.6.0 came from local source without a recorded Git revision. The checkout's `DESCRIPTION` reports 0.6.2; the snapshot does not substitute that version for the installed package. The local 0.6.0 source cannot be reconstructed exactly from its metadata. This refresh inspected package metadata only; installation and runtime compatibility were not tested.

Container definitions and build scripts remain under `inst/container/def/` and `inst/container/sh/`. The development definition, `container_dev.def`, consumes the snapshot and rebuilds R packages with `restore_r.py`; that script adds `patchwork` 1.3.2 but requires a supported pinned source for the local `beethoven` entry before a fresh rebuild can complete. Its separate Spark installer pins Spark 4.2.0, Scala 2.13, Java 21.0.1, and XGBoost 3.4.0; these are separate from the Conda OpenJDK 17 pin. Editing the snapshot does not update an existing SIF image. The older covariates and models definitions still use their own branch-based package installations; the models definition includes CUDA support, while current Spark fitting specifies the CPU.

`run.sh` requests one SLURM allocation on the `geo` partition with 20 CPUs and 250 GB of memory. Logs are written to `slurm/beethoven_<jobid>.out` and `.err`. The Snakemake core limit comes from the first script argument, then `SLURM_CPUS_PER_TASK`, then a fallback of `1`. The launcher does not request GPUs or pass `--nv`. Spark fitting connects from this allocation to the separately configured cluster, whose executor settings are independent of the launcher allocation.

GEOS-CF, HRRR, and HMS downloads each start 33 local mirai workers and call their respective `amadeus` download functions directly. The three pools can total 99 workers if their rules run concurrently, in addition to AQS and the parent processes. Each script sets `rate_limit = 2 / int_ndaemons`; the current `amadeus` runner multiplies this interval by the daemon count, giving each worker a nominal two-second request interval. The combined nominal rate is therefore 16.5 requests per second per pool, subject to transfer duration and throttle bursts.

GMTED starts seven local mirai workers, one per requested statistic, with the downloader's default rate limit. The other four static download scripts do not start worker pools. Each HRRR extraction script starts 100 mirai workers before its batch loop and stops them after extraction and joining have finished. The GEOS/HMS extraction scripts use `amadeusdb` and do not start mirai pools. Spatial CV preparation and Spark fitting also do not start mirai pools. The download and HRRR extraction rules declare no thread resources corresponding to those local pools, so Snakemake's core limit does not directly cap their child-process counts. Inputs, outputs, runtime state, logs, Spark warehouse files, and container images are ignored by Git.


## Contribution

To contribute developments or modifications, open a [Pull request](https://github.com/NIEHS/beethoven/pulls) into the `main` branch with a detailed description of the proposed changes. Pull requests must pass all status checks, and then will be approved or rejected by `beethoven`'s authors.

Utilize [Issues](https://github.com/NIEHS/beethoven/issues) to notify the authors of bugs, questions, or recommendations. Identify each issue with the appropriate label to help ensure a timely response.
