# Pipeline scripts

[Back to the project README](../../README.md)

These R scripts implement the stages dispatched by the [Snakemake rules](../rules/README.md). Inputs and outputs use the [artifact conventions](../../output/README.md); runtime settings are described in the [configuration guide](../../config/README.md). Unless a link points elsewhere, paths and shell commands in this guide are relative to the repository root.

- [Script catalog](#script-catalog)
- [Script naming](#script-naming)
- [Calendar and batches](#calendar-and-batches)
- [Monitoring observations](#monitoring-observations)
- [Training schedules](#training-schedules)
- [Covariates](#covariates)
- [Training imputation](#training-imputation)
- [Grid preparation](#grid-preparation)
- [Spark modelling](#spark-modelling)
- [Evaluation and plots](#evaluation-and-plots)

## Script catalog

| Script | Purpose |
| --- | --- |
| [a01_calendar.R](a01_calendar.R) | Generate dates, years, and date chunks |
| [a02_batch.R](a02_batch.R) | Generate separate training/grid UTC batches and boundaries |
| [b01_aqs.R](b01_aqs.R) | Download hourly AQS observations |
| [b02_geos.R](b02_geos.R) | Download hourly GEOS-CF collections |
| [b03_hrrr.R](b03_hrrr.R) | Download hourly HRRR f00/f01 surface files |
| [b10_hms.R](b10_hms.R) | Download daily HMS smoke polygons |
| [b20_nlcd.R](b20_nlcd.R) | Download annual NLCD land cover |
| [b21_nei.R](b21_nei.R) | Download 2017, 2020, and 2023 NEI inventories |
| [b22_tri.R](b22_tri.R) | Download annual US TRI releases |
| [b30_gmted.R](b30_gmted.R) | Download seven GMTED elevation statistics |
| [b31_koppengeiger.R](b31_koppengeiger.R) | Download Koppen-Geiger climate classes |
| [b32_ecoregions.R](b32_ecoregions.R) | Download EPA Level III ecoregion shapefiles |
| [b33_groads.R](b33_groads.R) | Download Americas roads geodatabase |
| [b34_population.R](b34_population.R) | Download 2020 population-density GeoTIFF |
| [c01_aqs.R](c01_aqs.R) | Prepare hourly monitoring-site observations |
| [c02_geos.R](c02_geos.R) | Extract and join GEOS-CF Parquet batches |
| [c03_hrrr.R](c03_hrrr.R) | Extract and join HRRR variables by time batch |
| [c10_hms.R](c10_hms.R) | Write daily HMS Parquet batches |
| [c20_nlcd.R](c20_nlcd.R) | Calculate annual NLCD buffer covariates with common columns |
| [c21_nei.R](c21_nei.R) | Assign NEI county totals to sites and observation years |
| [c22_tri.R](c22_tri.R) | Extract annual TRI with SedonaDB and save fitted kernel PCA recipes |
| [c30_gmted.R](c30_gmted.R) | Extract GMTED statistics across buffers |
| [c31_koppengeiger.R](c31_koppengeiger.R) | Calculate spatial climate-class covariates |
| [c32_ecoregions.R](c32_ecoregions.R) | Calculate spatial ecoregion covariates |
| [c33_groads.R](c33_groads.R) | Calculate and merge roads covariates by buffer |
| [c34_population.R](c34_population.R) | Calculate and merge population by buffer |
| [c40_spacetime.R](c40_spacetime.R) | Derive monitoring-site spacetime covariates |
| [c90_merge.R](c90_merge.R) | Merge features to Parquet and save the pre-imputation manifest |
| [c91_split.R](c91_split.R) | Separate retained training sites and withheld test sites and their feature datasets |
| [c92_impute.R](c92_impute.R) | Impute training predictors and save the fitted imputation model |
| [d01_outer.R](d01_outer.R) | Generate and validate outer spatial folds |
| [d02_inner.R](d02_inner.R) | Generate buffered inner folds within each outer analysis set |
| [d03_params.R](d03_params.R) | Sample candidate configurations for base learners |
| [d04_base.R](d04_base.R) | Tune base learners within inner folds and predict outer assessment sites |
| [d04_meta.R](d04_meta.R) | Fit Spark XGBoost meta learners |
| [d05_eval.R](d05_eval.R) | Impute withheld predictors with the training fit, predict base/meta learners, and save test metrics |
| [e00_grid.R](e00_grid.R) | Sample CONUS H3 sites and save spatial geometry and coordinates |
| [e01_grid.R](e01_grid.R) | Expand saved grid sites across initialized hourly batches |
| [e02_geos.R](e02_geos.R) | Extract and join grid GEOS-CF Parquet batches |
| [e03_hrrr.R](e03_hrrr.R) | Extract and join grid HRRR variables |
| [e10_hms.R](e10_hms.R) | Extract daily grid HMS covariates |
| [e20_nlcd.R](e20_nlcd.R) | Calculate annual grid NLCD with the training column schema |
| [e21_nei.R](e21_nei.R) | Assign NEI county totals to grid sites and observation years |
| [e22_tri.R](e22_tri.R) | Extract TRI for the full grid with SedonaDB and apply training PCA recipes |
| [e30_gmted.R](e30_gmted.R) | Extract grid elevation statistics by buffer |
| [e31_koppengeiger.R](e31_koppengeiger.R) | Calculate grid climate-class covariates |
| [e32_ecoregions.R](e32_ecoregions.R) | Calculate grid ecoregion covariates |
| [e33_groads.R](e33_groads.R) | Calculate grid roads covariates by buffer |
| [e34_population.R](e34_population.R) | Calculate grid population by buffer |
| [e40_spacetime.R](e40_spacetime.R) | Derive grid spacetime covariates |
| [e90_merge.R](e90_merge.R) | Merge grid covariates to Parquet and save the pre-imputation manifest |
| [e92_impute.R](e92_impute.R) | Apply the saved training imputation fit to grid predictors in row batches |
| [f01_base.R](f01_base.R) | Predict saved base models at grid sites |
| [f02_meta.R](f02_meta.R) | Predict saved meta models at grid sites |
| [g01_sites.R](g01_sites.R) | Map distinct site-hour contributions, training/test sites, and outer CV folds |
| [g02_eval.R](g02_eval.R) | Plot meta predictions against observations at withheld sites |
| [g03_map.R](g03_map.R) | Map grid predictions |
| [g04_time.R](g04_time.R) | Plot prediction time series |
| [g05_daily.R](g05_daily.R) | Animate daily ensemble predictions for June–September 2018 |
| [g06_hourly.R](g06_hourly.R) | Animate hourly ensemble predictions for August 2018 |

## Script naming

Script letters identify workflow tiers: `a` initialization, `b` downloads, `c` monitoring-site calculations, `d` modelling, `e` grid preparation, `f` prediction, and `g` evaluation and plots. Each tier has a corresponding rule file under `inst/rules/`. Within the `b`, `c`, and `e` tiers, numeric ranges group scripts as follows:

| Script numbers | Group | Examples |
| --- | --- | --- |
| `00–09` | Grid geometry, hourly data, and hourly index preparation | `b01_aqs.R`, `c02_geos.R`, `c03_hrrr.R`, `e00_grid.R`, `e01_grid.R` |
| `10–19` | Daily data | `b10_hms.R`, `c10_hms.R`, `e10_hms.R` |
| `20–29` | Annual data | NLCD (`20`), NEI (`21`), and TRI (`22`) in each of the `b`, `c`, and `e` tiers |
| `30–39` | Static data | `b30_gmted.R`, `b31_koppengeiger.R`, `b32_ecoregions.R`, `b33_groads.R`, `b34_population.R` |
| `40–49` | Derived covariates | `c40_spacetime.R`, `e40_spacetime.R` |
| `90` | Merge | `c90_merge.R`, `e90_merge.R` |
| `91` | Training/test split | `c91_split.R` |
| `92` | Imputation | `c92_impute.R`, `e92_impute.R` |

Keep each source's number consistent across tiers where it is used: GEOS is `02`, HRRR is `03`, HMS is `10`, NLCD through TRI use `20–22`, GMTED through population use `30–34`, and spacetime is `40`. Annual sources enter the `annual` merge inputs with one row per site and observation year. Population uses a fixed 2020 snapshot in the static tier. Derived covariates are calculated from locations, dates, or other inputs and can vary over time. The spacetime scripts produce hourly data and therefore enter the hourly merge inputs. The numeric groups do not change the sequential numbering of initialization, modelling, or prediction scripts.

The workspace `devel.R` contains interactive checks and is not a pipeline stage. Archived workflows and standalone historical experiments are outside this naming policy.

The local [`.lintr`](.lintr) checks object and function argument names in this directory for a representation prefix followed by lowercase snake case. Allowed prefixes are `chr`, `int`, `num`, `dbl`, `lgl`, `bin`, `df`, `dt`, `sf`, `list`, `mat`, `tbl`, `db`, `fn`, `date`, `time`, `rast`, `vect`, `recipe`, `rset`, `split`, and `plot`. Bare `x` and `y` are allowed for anonymous iteration callbacks, including nested iterations; the name-based exception also permits these names in assignments. This checks naming syntax; it does not verify runtime classes, the full artifact naming order, or loop iterator names.

Run `lintr::lint_dir("inst/scripts")` from the repository root to check the scripts without executing them. CI runs the same check and fails when lints are found. This directory enables the default linters with the custom naming rule above and disables `object_length_linter` to accommodate descriptive artifact names. The package check, `lintr::lint_package()`, uses the default linters for `R/` and `tests/`, including the default naming style for public functions. It excludes `inst/`; the separate script check covers this directory without including archived workflows.

## Calendar and batches

`initiate_calendar` depends on `config/config.yaml`, supplies dates and years to the download rules, and saves date-chunk metadata. Its script receives the configured start/end dates through `snakemake@params`. Updating the configuration file can schedule initialization even when previous parameter metadata is unavailable. `initiate_batch` expands those dates to UTC hours and writes separate batch definitions for the two domains:

| Domain | Setting | Current batch size | Initialization objects |
| --- | --- | --- | --- |
| AQS observations and training features | `int_config_batch240` | 240 hours (10 days) | `chr_feat_index_tmpl`, `list_feat_index_tmpl`, `list_feat_stamp_tmpl`, `chr_feat_stamp_tmpl` |
| Prediction grid | `int_config_batch24` | 24 hours (one day) | `chr_grid_index_tmpl`, `list_grid_index_tmpl`, `list_grid_stamp_tmpl`, `chr_grid_stamp_tmpl` |

Each set contains the full hourly sequence, grouped hours, start/end boundaries, and batch names, saved as `.qs` files under `output/init/`. Batch names use `YYYYMMDDHHMM_YYYYMMDDHHMM`; the start is inclusive and the end is exclusive. The final batch can be shorter. The configured range, January 1, 2018 through January 10, 2020, covers 17,760 hours, using 74 training batches and 740 grid batches. These initialization objects describe the full requested period; training source calculations use the missing-work schedules described below. Observations, indices, and merging use the full batch definitions. Annual sources use reporting years independently of hourly batches. Both TRI scripts request one reporting year per raw dataset with `batch = 1L`; training uses scheduled site subsets and a fixed initial PCA basis, while grid processing applies that basis to the full requested grid. A different grid time-batch size does not require changing the training batch contents or recalculating annual source data for unchanged sites and years.

## Monitoring observations

`c01_aqs.R` reads hourly observations in GMT through `amadeus::process_aqs()` and converts the timestamps to UTC. It downloads and caches the EPA method and qualifier lookup tables under the AQS input directory. Its QC filters require complete site/time/POC identifiers, finite measurements, `Micrograms/cubic meter (LC)` units, FRM/FEM method types, and values within the continuous method's published measurement range. Unknown method limits or qualifiers and most quality-assurance qualifiers are marked for review; null-data qualifiers and other failed checks are excluded. Only rows marked `keep` enter training. The QA qualifiers `V`, `1V`, and `VB` are exempt from the review filter.

Among QC-passing rows, the script selects one parameter occurrence code (POC) per site across the full study period, preferring the most distinct observed hours and breaking ties with the lowest POC. Hours available only from other POCs are discarded. Exact duplicate output rows are removed before checking for unique site-time observations and deriving monitoring locations. Each observation batch is saved beneath `output/train/feat/aqs/`, with paths in `output/train/feat/db_train_obs_aqs_sptmpl.qs`. AQS batches are rewritten in full whenever this script runs, including after changes to QC, POC selection, or the study period. Extending the study period can change the selected POC and introduce new sites; existing batch filenames do not establish that their contents remain current.

## Training schedules

AQS preparation keeps the full `sf_train_sites_sp` and writes two schedules: `list_train_feat_schedule_daily_tmpl` for GEOS/HRRR/HMS and `list_train_feat_schedule_annual_tmpl` for NLCD/NEI/TRI. Tasks contain sites, dates or years, and an output version. Added sites are scheduled for previous periods, and all current sites for added periods. Static sources use the full sites directly.

The state in `output/train/schedule/list_train_feat_schedule_state_tmpl.qs` persists the version, requested sites/dates, and completed baseline. Both `c01_aqs.R` and `c90_merge.R` receive its path through `snakemake@params[["chr_train_feat_schedule_state_tmpl"]]`. The same request retains its version on retry. `c90_merge.R` advances completion only after all covariates and joins succeed and the merged-data manifest is saved. This records covariate completion before the separate split and imputation stages; `c91_split.R` and `c92_impute.R` do not update the state. Changes to the state file's contents alone do not trigger Snakemake rules. This extension workflow assumes existing coordinates, calculation settings, and source definitions remain unchanged.

The six temporal scripts use the exported `beethoven::task_directory()`, `task_read()`, `task_save()`, and `source_manifest()` functions in `R/schedule.R` for bookkeeping. These replace the earlier `plan()`, `coverage()`, `commit()`, and `manifest()` API. Scheduling and version assignment remain in `c01_aqs.R`. Each source writes under `vN/<start>_<exclusive-end>/` or `vN/<year>/`, with a task record holding the request and completed file paths. On retry, `task_read()` looks within the assigned version and permits reuse when the request matches and the recorded files exist and are nonempty. Progress is represented by individual task records rather than a batch counter. Source manifests accumulate completed paths across versions; hourly/daily paths are regrouped under the current AQS batch labels. Empty schedules retain earlier completed outputs. HMS joins its raw cache to the scheduled sites before recording completion, excluding any surplus legacy locations.

Derived spacetime values remain unversioned. Their cache records the full sites and trend period, reusing unchanged requests and regenerating all batches when either changes.

## Covariates

### Annual sources

The `b20`–`b22`, `c20`–`c22`, and `e20`–`e22` scripts download and prepare NLCD, NEI, and TRI. Both domains save long tables keyed by `site_id` and `year`, with predictors in columns. Each `db_<domain>_feat_<source>_sptmpl.qs` manifest lists the annual Parquet files consumed by `join_covariates(annual = ...)`; the tables need not be combined into a single file before joining.

| Source | Download and calculation | Annual predictors |
| --- | --- | --- |
| NLCD | Land-cover rasters for the configured study years; calculate each configured buffer radius | Land-cover classes at each radius |
| NEI | Download inventories for 2017, 2020, and 2023; current processing uses 2017 and 2020 county totals | One `TRF_NEINP_0_00000` value per site/year |
| TRI | US releases for the configured study years; fugitive and stack air releases weighted at each configured decay range | Five kernel principal components per range, currently 15 predictors |

NLCD training takes the union of columns across years, adding absent class columns as zero while preserving existing missing values. Grid NLCD reads the training manifest to match that schema, fills absent classes with zero, and drops grid-only columns. Existing annual files are reused when their columns match; schema changes trigger rewriting.

NEI assigns the latest supported inventory to each observation year: 2017 for 2017–2019 and 2020 for 2020–2022. Training reads each required inventory once, then calculates each missing annual task for its scheduled sites. Grid processing calculates each needed inventory once for its fixed sites and writes the missing observation years separately. The current `amadeus` processing aggregates on-road emissions across pollutants into a county total in short tons and assigns it using 2020 county boundaries, without a radius buffer. Sites in the same county share a value, and unmatched sites retain `NA`. Both NEI scripts stop for study years outside 2017–2022; downloading the 2023 inventory does not yet enable processing it.

Training TRI calls `amadeusdb::sedona_tri()` for unfinished annual tasks and their site subsets. Grid TRI calls it across the full grid and configured years. Both select `FUGITIVE_AIR` and `STACK_AIR`. They pass `int_config_radii` as exponential decay ranges, use the default facility-search cutoff of five times each range, and leave locations unbuffered with `radius = 0L`. `batch = 1L` controls reporting years per raw dataset; distance blocking is managed inside `sedona_tri()`. The returned paths may identify individual Parquet files or dataset directories. Training reads these through SedonaDB; grid TRI resolves them with `beethoven::parquet_connect()` and streams selected columns through DuckDB.

For the initial fit, training collects the raw chemical-specific predictors across the scheduled sites and years into R and fills missing release values with zero. For each range, a `recipes` recipe removes zero-variance columns, normalizes the remaining predictors, and fits five kernel components with `step_kpca()`. This transformation is fitted jointly across the initial training sites and years before model CV. Later runs collect only unfinished tasks and apply the saved transformation. The fitted recipes, raw column names, initial years, and ranges are saved to the declared output `output/train/feat/tri/list_train_feat_tri_pca.qs`.

Grid TRI checks for duplicate site/year keys across the raw dataset, selects the training input columns, and streams at most 5,000 rows at a time (`int_grid_tri_batch` in `e22_tri.R`). Each batch adds absent columns and fills missing release values with zero before applying the saved recipes through `recipes::bake()`. SedonaDB writes each completed grid batch as one Parquet file; training retains its multi-file writer. Training scores use version/task `join/` directories, and the cumulative manifest retains completed scores across versions. The initial recipes are retained at `output/train/feat/tri/v1/list_train_feat_tri_pca.qs` and republished at the existing public recipe path. Later training tasks apply those recipes without refitting; a deliberate refit requires rebuilding all active scores. The migrated combined baseline remains under `tri/v1/join/`. Grid scores use `output/grid/feat/tri/join/run_<unique-id>/part_<batch>.parquet`, with the manifest published only after the current run completes. Grid reruns still apply PCA to all requested years.

Completed training TRI tasks skip extraction and score calculation. Unfinished tasks can reuse existing raw extraction caches; grid reruns also reuse raw caches and apply the saved training recipes. A changed PCA recipe requires regenerated reduced scores and affected downstream results, even when the raw covariates remain reusable. See [annual data filenames](../../output/README.md#annual-data-filenames) for the current layout. File-existence checks do not verify changed sites, radii, or source contents; follow the [cache rebuilding guidance](../../output/README.md#tracking-and-referenced-data) when those inputs change.

### Static sources

The static download scripts use the following selections and subdirectories beneath `chr_config_dir`:

| Script | Source selection | Subdirectory | Extracted format |
| --- | --- | --- | --- |
| `b30_gmted.R` | Seven statistics at `7.5 arc-seconds` | `gmted/` | Arc/Info grids in `*_grd` directories |
| `b31_koppengeiger.R` | `Present`, `0.0083` degrees | `koppengeiger/` | GeoTIFF rasters |
| `b32_ecoregions.R` | EPA Level III US ecoregions | `ecoregions/` | Shapefiles |
| `b33_groads.R` | `Americas`, `Geodatabase` | `groads/` | `.gdb` geodatabase |
| `b34_population.R` | 2020 population density, `30 second`, `GeoTIFF` | `population/` | GeoTIFF raster |

All five scripts retain their ZIP archives (`remove_zip = FALSE`), extract the downloaded data, and save download summaries as `output/download/list_dl_<source>.qs` with `hash = FALSE`. The `amadeus` downloaders place archives in each source's `zip_files/` directory and extracted data in `data_files/`. GEOS-CF, gRoads, and population read their NASA Earthdata token from `input/.hidden/chr_nasa_earthdata_token.txt`, relative to the repository working directory.

The `c30_gmted.R` through `c34_population.R` scripts recalculate static covariates for the full monitoring-site set whenever dispatched. Their outputs remain unversioned and enter the `static` list in `c90_merge.R`, matching observations by `site_id`.

| Script | Calculation | Rule output under `output/train/feat/` |
| --- | --- | --- |
| `c30_gmted.R` | Seven elevation statistics at each configured buffer radius | `db_train_feat_gmted_sp.qs` |
| `c31_koppengeiger.R` | Climate-class indicators at site locations | `db_train_feat_koppengeiger_sp.parquet` |
| `c32_ecoregions.R` | Ecoregion covariates at site locations | `db_train_feat_ecoregions_sp.parquet` |
| `c33_groads.R` | Roads covariates at each configured buffer radius | `db_train_feat_groads_sp.parquet` |
| `c34_population.R` | Population density from the fixed 2020 raster at each configured buffer radius | `db_train_feat_population_sp.parquet` |

Training GMTED recalculates and overwrites each statistic/radius file, then joins those files by `site_id` into `output/train/feat/gmted/join/`. gRoads and population combine their radius-specific tables with `beethoven::reduce_merge()` using `all.x = TRUE` and `all.y = TRUE`. Koppen-Geiger, ecoregions, and gRoads remove the descriptive metadata column before saving. The four single-file writers use their declared `snakemake@output` paths and do not create additional `.qs` manifests.

The `e30_gmted.R` through `e34_population.R` scripts calculate the same static sources at H3 center points, using the configured buffer radii where applicable. All five `db_grid_feat_<source>_sp.parquet` outputs pass directly into the `static` list in `e90_merge.R`. Grid GMTED defines its seven statistic/code pairs locally, combines them with the configured radii, and has no dependency on the training iterator. It reuses its statistic/radius cache files under `output/grid/feat/gmted/`, reads them as tables, and joins them by `site_id` with `beethoven::reduce_merge()` before writing `db_grid_feat_gmted_sp.parquet`. Training GMTED retains its joined-file manifest.

### GEOS-CF

`b02_geos.R` downloads GEOS-CF into `<chr_config_dir>/geos/<collection>/`. Both extraction scripts read those same collection directories, which contain `.nc4` files directly, without a `data_files` subdirectory. Filenames follow `GEOS-CF.v01.rpl.<collection>.<YYYYMMDD>_<HHMM>z.nc4`; the hourly-average collections use timestamps from `0030` through `2330`.

Training and grid extraction currently retain the same 23 GEOS-CF variables:

| Collection | Active variables |
| --- | --- |
| `aqc_tavg_1hr_g1440x721_v1` | Four gases: `CO`, `NO2`, `O3`, `SO2` |
| `chm_tavg_1hr_g1440x721_v1` | 19 variables covering total and component PM2.5, aerosol precursors, and gas-phase chemistry; see [c02_geos.R](c02_geos.R) for the complete list |

`c02_geos.R` defines the active variables and saves `list_iter_geos.qs`; `e02_geos.R` reads that same list to keep grid extraction aligned with training. Downloads retrieve the complete files for both collections.

Training GEOS iterates over the daily/hourly site schedule, using `geos/vN/<start>_<end>/raw/` and `join/`. Completed tasks skip extraction and joining. Grid GEOS still uses initialized grid batches and the unversioned `geos/raw/` and `geos/join/<start>_<end>/` layout. Both extract with `radius = 0` and join active variables by `site_id`, `time`, and `level`. Each source manifest stores the joined paths by batch name. Extraction receives the batch's date range and hourly batch length; source collection directories and files remain required when reusing extraction caches.

Grid GEOS and HRRR return the existing Parquet paths when a batch's join directory is nonempty, skipping extraction and joining for that batch. This check does not verify completeness or the variable schema. Rebuild affected joins after expanding the variable lists; rerunning the rule alone can reuse stale joined data. Training GEOS and HRRR skip extraction and joining when a task record matches the request and references existing nonempty files. Unfinished tasks reuse available raw caches, calculate missing raw data, and write their joins.

### HMS and GDAL

GEOS and HMS scripts in both domains load the Conda environment's `libgdal.so.39` before extraction. HMS derives the unique dates in each hourly batch and extracts daily smoke covariates for that date range.

### HRRR

The HRRR download rule calls `b03_hrrr.R` for CONUS `2d surface` files, covering all 24 hourly cycles and forecast hours `f00` and `f01`. Files are saved beneath `<chr_config_dir>/hrrr/conus/`. `c03_hrrr.R` defines 20 variables and saves `list_iter_hrrr.qs`; `e03_hrrr.R` reads the same list for grid extraction. Both use `radius = 0`, pass full metadata `layer_name` strings to `process_hrrr()`, and set `GDAL_DATA` and `GRIB_RESOURCE_DIR` to the named Conda environment's GDAL data directory.

| Group | Predictor columns |
| --- | --- |
| Near-surface temperature and humidity | `tmp_2magl_0`, `dpt_2magl_0`, `rh_2magl_0`, `spfh_2magl_0` |
| Wind at 10 m and 80 m | `ugrd_10magl_0`, `vgrd_10magl_0`, `ugrd_80magl_0`, `vgrd_80magl_0` |
| Boundary layer and surface exchange | `hpbl_sfc_0`, `shtfl_sfc_0`, `lhtfl_sfc_0`, `fricv_sfc_0` |
| Surface pressure and temperature | `pres_sfc_0`, `tmp_sfc_0` |
| Downward radiation | `dswrf_sfc_0`, `dlwrf_sfc_0` |
| Column moisture and clouds | `pwat_eatml_0`, `lcdc_lcy_0`, `tcdc_eatm_0` |
| One-hour precipitation | `apcp_sfc_0` |

The first 19 variables use `f00`; precipitation uses `f01` with one-hour accumulation.

Training HRRR writes each variable under `hrrr/vN/<start>_<end>/raw/` for the scheduled sites and hours. Grid HRRR keeps its initialized batches under `hrrr/raw/`. Both reuse existing raw files. Source dates are shifted by the forecast lead so the first valid `f01` hour can read the preceding day's cycle; extracted rows are then restricted to the batch's UTC hours. Each script joins the active variables by `site_id` and `time`. Training uses each task's `join/` directory and a cumulative batch manifest; grid uses `hrrr/join/<start>_<end>/`.

Training HRRR sizes its mirai pool from `snakemake@threads` (64 configured), starts it only for a task with missing expected raw files, and stops it when that task finishes or fails. Completed tasks and tasks with all raw files present do not start workers. Training GEOS requests 8 threads and sets Sedona query partitions from that allocation; together, the training rules request 72 threads and can run concurrently with a 100-core Snakemake budget once their inputs are ready. The grid GEOS/HRRR rules each request 100 threads, so they run separately under that budget. Both grid scripts set Sedona query partitions from their allocated threads. Grid HRRR retains an extraction pool capped by both `snakemake@threads` and the largest initialized batch's hour count (24 by default), and limits internal OpenMP, BLAS, and GDAL threading to one thread. The grid script replaces `amadeus`'s internal `calc_check_time()` with a no-op in its R session to skip the expensive per-row timestamp check. It still converts batch times to UTC and filters extracted rows to those hours. Download failures and missing valid hours remain separate data-quality issues; an existing raw cache is not refreshed automatically when source files are later recovered.

### Spacetime and feature merging

Both feature merges pass GEOS, HRRR, and derived spacetime covariates as hourly data, HMS as daily data, NLCD/NEI/TRI as annual data, and all five static sources to `amadeusdb::join_covariates()`. Annual values match by `site_id` and the year of each hourly observation or grid timestamp; they are repeated across the matching hours during the merge.

The spacetime scripts use the full configured date range as a fixed trend reference for every batch. They calculate all hours of the dates covered by each batch. Both domains reuse existing Parquet files only when the saved sites and full date range match; otherwise they regenerate all requested batches. Each writes `list_<domain>_feat_spacetime_request_sptmpl.qs` beside its batch files after successful completion. A missing request record also triggers regeneration, including on the first run after introducing grid request tracking. The training and grid merges select matching source-manifest entries by batch name, use observations or grid indices as their respective inputs, and write to `output/<domain>/feat/merge/<start>_<end>/`. Both pass `prefix = FALSE` and `na_omit = FALSE`, then flatten the returned paths into a dataset manifest. `c90_merge.R` saves `output/train/feat/db_train_feat_merge_sptmpl.qs` for splitting; `e90_merge.R` saves `output/grid/feat/db_grid_feat_merge_sptmpl.qs` for grid imputation.

## Training imputation

`c91_split.R` separates the merged observations by site into retained training and withheld test datasets. It creates five spatial folds using 100,000-meter square cells in CRS 5070, then randomly selects one split with seed `20260904`. This gives approximately 80% training and 20% test sites; exact counts depend on the block allocation. All observations for a site stay in its assigned partition. The script writes each partition's feature manifest and site object under `output/{train,test}/feat/` and `output/{train,test}/sites/`. Both subsequent CV stages use only the retained training sites.

`c92_impute.R` reads `db_train_feat_split_sptmpl.qs` and collects the retained training dataset through SedonaDB. It defines `Sample_Measurement` as the outcome, `site_id` and `time` as identifier/drop columns, and all remaining columns except `level` as predictors. It converts the predictors to a dense matrix and calls `beethoven::impute(type = "svd")`, which fits softImpute and completes the training matrix. The completed columns replace their counterparts while preserving observed predictor values, identifiers, the outcome, and row order.

Each execution writes a new multi-file Parquet dataset under `output/train/feat/impute/run_<unique-id>/`. The script saves that run's paths to `db_train_feat_sptmpl.qs`, the three `chr_train_feat_*var.qs` objects, and the fitted imputer as `list_train_feat_fits.qs` under `output/train/feat/`. Training imputation precedes internal CV. `d05_eval.R` applies the saved column factors to withheld rows without refitting them or using the withheld outcome. Existing unscaled softImpute fit lists remain supported. Reinstall the package after changing `R/impute.R` before dispatching scripts that call `beethoven::impute()`.

## Grid preparation

Grid prediction uses a fixed CONUS sample of up to 100,000 H3 center points. For the configured January 1, 2018 through January 10, 2020 period, 100,000 sites produce 1.776 billion site-hours, with index preparation and covariate merging split into daily batches.

`e00_grid.R` retrieves 2025 Census cartographic state boundaries with `tigris::states(cb = TRUE, resolution = "500k", year = 2025)`, retains the contiguous 48 states and District of Columbia, and validates and unions their geometry in WGS84 (EPSG:4326). The resulting generalized boundary is cached as `<chr_config_dir>/conus/sf_conus.gpkg` and reused on subsequent runs.

The script generates all H3 cell IDs within that boundary at `int_grid_res` (currently resolution 8), removes duplicate and missing IDs, and samples up to 100,000 cells without replacement using the fixed R seed `20260904`. The sample size and seed are currently set in the script. Sampling occurs after `polygon_to_cells()` and before conversion to `sf` center points and hourly expansion. It reduces downstream processing but does not shorten the initial CONUS H3 enumeration.

The sampled centers retain EPSG:4326 coordinates and their H3 IDs as `site_id`. `e00_grid.R` saves the geometry as `output/grid/sites/sf_grid_sites_sp.qs` and the `site_id`, `lon`, and `lat` table as `dt_grid_sites_sp.qs` in the same directory. Its rule, `prepare_grid_sites`, has no temporal or model inputs. Extending the date range leaves these spatial objects unchanged. Introducing the new coordinate-table output causes a one-time rerun if that file is absent; the script writes both spatial outputs together.

`e01_grid.R`, dispatched by `prepare_grid_time_sites`, reads that coordinate table and expands the same sites across each initialized 24-hour grid batch. It rewrites `index_<start>_<end>.parquet` files for the full requested period and saves `db_grid_index_sptmpl.qs` under `output/grid/index/`. Only `e90_merge.R` consumes these expanded site-time files. Covariate extraction uses spatial locations and temporal requests separately; the 24-hour grid and 240-hour training batch definitions remain in `a02_batch.R`.

Grid GEOS and HRRR extraction reuse their training-stage variable lists. GMTED defines its own iterator from the seven statistics and configured radii. Grid NLCD depends on the training NLCD schema, and grid TRI depends on the fitted training PCA recipes. NEI uses the same inventory-year mapping in both domains.

Both `e22_tri.R` and `e92_impute.R` use `beethoven::parquet_connect()`, `parquet_reader()`, and `parquet_close()` for file discovery, selected-column streaming, and connection cleanup. The scripts retain their own validation, transformations, SedonaDB writes, and manifest publication. Reinstall `beethoven` after adding or changing these package functions before dispatching the scripts.

`e92_impute.R` reads compressed Parquet through DuckDB and streams decoded Arrow record batches in chunks of at most 50,000 rows, configured by `int_grid_impute_batch` in the rule. It selects the saved training identifier and predictor columns, passes predictors in training order to `beethoven::impute(fit = list_train_feat_fits)`, and preserves identifiers and observed values. The saved training factors are reused without refitting; results do not depend on the row-batch boundaries. Each completed chunk is written with `sedonadb::sd_write_parquet()` as a separate part under `output/grid/feat/impute/run_<unique-id>/`. The script saves `db_grid_feat_sptmpl.qs` only after all chunks finish, referencing only that run. `f01_base.R` reads this imputed manifest before base predictions feed `f02_meta.R`.

Changes to the boundary, resolution, or sampled sites require regenerating the contents of `output/grid/sites/`, `index/`, `feat/`, and `pred/`. This includes cached Parquet data as well as `.qs` manifests, because extraction scripts reuse existing cache files. Downloaded source data, training outputs, and fitted models can be retained when only prediction locations change.

## Spark modelling

`d03_params.R` and `d04_base.R` implement the nested base-fitting branch. The `cv_params` rule passes the configured `int_base_iter` to `d03_params.R`; the script currently overrides it to `1L` and defines four candidates per learner and sampling seed `20260906`. Parameter generation samples without replacement from 16 inexpensive configurations: depth 2–3, 5–10 boosting rounds, learning rate 0.1/0.2, row sampling 0.5/0.8, column sampling 0.5, minimum child weight 1, and L2 regularization 1. All sampled configurations are distinct across learners. The grid therefore supports at most four learners with four candidates each; enlarge it before removing the override with the configured count of 10 learners. The saved `output/cv/base/list_base_params_grid.qs` fixes those candidate assignments across every inner and outer fold.

`fit_base` passes the training manifest, outer parameters, fold indices, and sampled grid to `d04_base.R` through named Snakemake inputs. The script calculates inner MAE over all held-out observations, selects the first candidate in grid order when losses tie, and refits selected configurations on the full outer analysis set, including sites excluded from individual inner analysis folds by buffering. The current budget of one learner, four candidates, five outer folds, and four inner folds requires 80 inner fits and five outer refits. It saves the outer OOF manifest under `output/train/pred/base/nested/` and the nested results/model metadata under `output/model/base/nested/`; inner candidate predictions and native models remain in per-fold subdirectories. All retained training hours are used, so short boosting runs reduce fitting cost but do not remove data-loading overhead. These outputs do not yet feed meta fitting or external validation, which retain the existing workflow below.

The previous [d01_cvbase.R](../archive/R/d01_cvbase.R), [d02_base.R](../archive/R/d02_base.R), and [d03_cvmeta.R](../archive/R/d03_cvmeta.R) are archived unchanged under `inst/archive/R/`. Their `prepare_base_cv` and `prepare_meta_cv` rules and the old implementation of `fit_base` have been removed; the `fit_base` name now identifies the nested fitting stage. The remaining meta fitting, evaluation, and grid prediction rules still consume the saved legacy artifacts; those inputs must already exist until these stages are migrated to nested CV.

The archived CV scripts used CRS 5070, five spatial folds, square 100,000-meter cells, and a 50,000-meter buffer, with 10 base and 5 meta repeats. Their saved indices contain analysis and assessment `site_id` values by repeat and fold; Spark selects all available times for those sites.

For reference, the archived `d02_base.R` used the base settings below; the remaining `d04_meta.R` uses the meta settings with its saved legacy folds. These are separate from the quick-run grid in `d03_params.R`. The archived CV scripts generated base and meta indices separately without setting an R seed.

| Parameter | Base setting | Meta setting |
| --- | --- | --- |
| `max_depth` | `10` | `4` |
| `min_child_weight` | `1` | `1` |
| `eta` | `0.2` | `0.05` |
| `num_round` | `300` | `100` |
| `subsample` | `1` | `1` |
| `colsample_bytree` | `0.5` | `1` |
| `lambda` | `30` | `1` |

This legacy configuration used all eligible training rows per tree, half the predictor columns for each base tree, and all columns for meta trees. It produced 50 base and 25 meta native boosters across five-fold repeats. Learners varied by spatial partition rather than hyperparameters. The helper does not select a winning learner automatically, and the plotting scripts average all available meta learners equally.

The fitting and prediction scripts use the exported `beethoven::fit_xgb_spark()` and `beethoven::predict_xgb_spark()` functions. Reinstall `beethoven` after changing these functions so pipeline jobs use the updated package. `fit_xgb_spark()` fits one model per supplied learner and fold, saves its native booster under `output/model/<learner>/`, and predicts assessment sites. It materializes fold predictions before releasing fold caches, stacks predictions within each learner, and writes a per-learner dataset under `data_by_model/`. Those datasets are read back and joined by `site_id` and `time` into the combined OOF dataset under `data/`. The metadata identifies learners using the `rset` field. The returned list contains prediction paths, metrics, and model metadata, saved separately by the scripts.

`predict_xgb_spark()` reloads the native fold models and assembles predictors in the saved order. Each fold appends predictions to the same rows; fold averages are calculated row by row, retaining one `base_NNN` or `meta_NNN` column per learner. Prediction flows from input partitions to Parquet output without caching the full dense grid or shuffling rows to aggregate and join learner results. Base grid predictions feed the meta grid prediction step. Feature assembly uses dense vectors to preserve explicit zeros and retains missing predictors as NaN. Grid prediction does not require the outcome column and ignores the optional fitting row limit. The prediction helper reads the complete feature manifest; the 24-hour preparation batches do not create separate prediction jobs.

Models use CPU histogram training (`hist`), objective `reg:squarederror`, and evaluation metric `rmse`. An explicit `params` data frame must have one row per learner and the columns `num_round`, `max_depth`, `eta`, `min_child_weight`, `subsample`, `colsample_bytree`, and `lambda`; it is checked before Spark connects. Without it, the helper uses depth 8, learning rate 0.1, minimum child weight 1, row/column sampling fractions 0.8, L2 regularization 1, and the configured boosting rounds. The stored `normalize` and `metric` fields in the common parameter list are not passed into this helper.

Cluster connection details, executor settings, worker limits, and thread validation are documented under [Spark runtime settings](../../config/README.md#spark-runtime-settings).

### Covariate passthrough

`d04_base.R` passes these 16 predictor names to `fit_xgb_spark(passthrough = ...)`, retaining the selection used by the archived base script:

| Group | Columns retained beside base predictions |
| --- | --- |
| Time | `tm_diurnal_sin_1`, `tm_diurnal_cos_1`, `tm_annual_sin_1`, `tm_annual_cos_1` |
| HMS smoke | `light_00000`, `medium_00000`, `heavy_00000` |
| GEOS-CF composition | `pm25_rh35_gcc_0`, `co_0` |
| HRRR mixing and transport | `hpbl_sfc_0`, `ugrd_10magl_0`, `vgrd_10magl_0`, `fricv_sfc_0` |
| HRRR humidity, temperature, and precipitation | `rh_2magl_0`, `tmp_2magl_0`, `apcp_sfc_0` |

Passthrough does not restrict the base fitting predictors. The helper joins these columns once onto the combined base OOF output before writing it, and records the selection in model metadata. Base grid prediction defaults to `models$passthrough` and carries the same columns through its existing prediction write, without an extra merge script or duplicate merged prediction dataset.

`d04_meta.R` derives its predictors from the saved legacy base OOF schema, excluding the identifiers and response. With the legacy learner counts and passthrough set, this gives 10 base predictions, 16 covariates, and `lon`/`lat`. The expanded GEOS suite and annual covariates enter base fitting through the merged feature schema; adding base features does not automatically add them to the passthrough set. Meta fitting leaves passthrough at its default `NULL`: the covariates are used as predictors but are not retained in the meta prediction output.

## Evaluation and plots

`fit_evaluation` dispatches `d05_eval.R` using the split features and saved legacy base/meta models. The remaining `fit_meta` rule can produce its meta model from existing legacy inputs; the archived base-model producer is no longer in the workflow. All feature, model, and fit objects are named Snakemake inputs. Its outputs are the imputed test-feature manifest, the base/meta test-prediction manifests, and base/meta evaluation tables in QS and CSV formats under `output/test/`. Parquet datasets remain referenced through their manifests. Metrics include per-learner and equal-weight ensemble RMSE, MAE, bias, R², and valid/missing pair counts. Outcomes are excluded from imputation and prediction, then joined by `site_id` and `time` for evaluation.

[g01_plot.smk](../rules/g01_plot.smk) dispatches the plotting scripts through Snakemake when their targets are requested. The current `rule all` requests outputs from `cv_inner`, `fit_base`, `fit_evaluation`, `plot_sites`, and `plot_evaluation`. Withheld-site evaluation and its plot use the saved legacy models; the site-hours and train/test split maps can run after site splitting. Grid prediction and its plots require explicit targets. Each script reads its named `snakemake@input` entries and writes to its named `snakemake@output` entries. Static plots use `ggplot2::ggsave()` with `ragg::agg_png`; both animations use `gganimate` and `gifski`. All six plotting rules declare `plot_slot=1`; `run.sh` supplies a total of one slot so they run one at a time.

| Rule | Script | Files under `output/plots/` |
| --- | --- | --- |
| `plot_sites` | `g01_sites.R` | `gg_train_sites_hours_sp.png`, `gg_train_sites_split_sp.png`, `gg_train_sites_outer_cv_sp.png` |
| `plot_evaluation` | `g02_eval.R` | `gg_test_meta_mean_observed.png` |
| `plot_maps` | `g03_map.R` | `gg_grid_meta_mean.png`, `gg_grid_meta_members.png` |
| `plot_timeseries` | `g04_time.R` | `gg_grid_meta_timeseries.png` |
| `plot_daliy_animation` | `g05_daily.R` | `gg_grid_meta_daily.gif` |
| `plot_hourly_animation` | `g06_hourly.R` | `gg_grid_meta_hourly.gif` |

`g01_sites.R` maps AQS sites colored by `COUNT(DISTINCT time)` from the full merged covariate manifest. It includes both training and withheld sites before splitting, retains hours with missing covariates for later imputation, and assigns zero to sites absent from the merged rows. SedonaDB aggregates before collecting one row per site. This map uses a continuous Viridis scale and CONUS state boundaries in EPSG:5070. A second map reads the saved training/test site geometries and shows training sites as blue circles and test sites as orange triangles. A third map reads `list_outer_cv_idx.qs` and shows one panel per outer fold, with analysis and assessment sites distinguished by color and shape and their counts in the panel labels. All three maps are included in the default targets and have no model-fitting dependencies.

`d01_outer.R` supplies the plot's outer-fold indices through `cv_outer`. It partitions retained training sites into five spatial folds using 100 km square cells, no buffer, and seed `20260904`, and checks complete, disjoint coverage. Its parameters and site indices are saved under `output/cv/outer/`; the remaining meta-fitting rule retains its saved legacy inputs until it is migrated to nested CV.

`d02_inner.R` runs through `cv_inner`, consuming those outer artifacts and the retained training-site geometry. With seed `20260905`, it creates four inner folds within each outer analysis set using the same 100 km cells and a 50 km buffer. Both scripts validate memberships with `beethoven::assert_cv_folds()`; inner validation allows buffered analysis exclusions while requiring assessment coverage exactly once. The nested list is saved as `output/cv/inner/list_inner_cv_idx.qs` and is included in `rule all`.

`g02_eval.R` reads the withheld meta prediction manifest, the withheld feature manifest containing observed outcomes, model metadata, and `dt_test_eval_meta.qs`. It joins predictions to observations by `site_id` and `time` in SedonaDB and plots up to 5,000 sampled site-hours per meta learner. Density coloring uses up to 30 nearest neighbours, reduced for small samples. The scatter sample is shared across learners; facet metrics come directly from the full withheld-set evaluation in `d05_eval.R`. Plotting therefore waits for `fit_evaluation` and has no grid-prediction dependency.

`g03_map.R` reads the grid-site geometry and meta prediction manifest, then calculates time-averaged predictions by site in SedonaDB. It plots the mean across learners and a separate panel for each learner. `g04_time.R` reads the same prediction manifest and plots hourly ensemble means at three selected H3 sites, breaking lines across missing hours. Both scripts select the same three sites using an ordered site list and seed `20261117`; the maps label those sites A, B, and C. They discover the available `meta_NNN` columns from the Parquet schema, so the learner count follows the saved predictions.

The rules declare fixed PNG/GIF filenames. Re-running a plot rule replaces its corresponding files; the scripts do not append timestamps. Grid plots and animations use equal-weight means across all saved meta learner columns, without automatic selection by evaluation score.

### Animated grid maps

Both scripts draw circular site markers over a grey missing-data background, with CONUS state boundaries projected to EPSG:5070. Each animation keeps its map extent and colour limits fixed across frames. An hourly ensemble value is used only when every meta learner has a finite prediction.

| Script | UTC period | Frame values | Frames at complete coverage | Playback |
| --- | --- | --- | --- | --- |
| `g05_daily.R` | June 1–September 30, 2018, inclusive | Daily mean of available finite hourly ensemble values | 122 | 10 frames/s |
| `g06_hourly.R` | August 1–31, 2018, inclusive | Hourly ensemble mean, without averaging across hours | 744 | 20 frames/s |

Date filters, dimensions, and playback speed are set directly in the scripts. Both currently render 800 × 500 pixels at resolution 80 with `device = "ragg_png"`, a white background, and a looping `gifski_renderer()`. Changing the configured study dates does not change these fixed animation windows.

SedonaDB filters and aggregates before collecting plotting data into R and joining projected coordinate columns. `gganimate::transition_manual(day)` or `transition_manual(hour)` then produces discrete frames. The full plotting table remains in memory: approximately 12.2 million site-days for the daily window and 74.4 million site-hours for the hourly window at 100,000 sites. Serializing plot jobs limits overlapping memory use but does not reduce the memory required by an individual animation. The animation dependencies are `gganimate`, `gifski`, `png`, and `ragg`.
