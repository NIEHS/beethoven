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
| [c91_impute.R](c91_impute.R) | Impute the full monitoring-site predictor dataset and save the fitted imputer |
| [c92_split.R](c92_split.R) | Separate retained training sites and withheld validation sites and their imputed feature datasets |
| [d01_outer.R](d01_outer.R) | Generate and validate outer spatial folds |
| [d02_inner.R](d02_inner.R) | Generate buffered inner folds within each outer analysis set |
| [d03_base.R](d03_base.R) | Generate base candidates, tune within inner folds, and predict outer assessment sites |
| [d04_meta.R](d04_meta.R) | Tune one meta learner on fixed base OOF predictions using the outer folds |
| [d05_refit.R](d05_refit.R) | Refit selected base/meta learners on all retained training data and predict validation sites |
| [d06_eval.R](d06_eval.R) | Evaluate saved base/meta predictions at validation sites and save metrics |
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
| [e91_impute.R](e91_impute.R) | Apply the saved training imputation fit to grid predictors in row batches |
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
| `91` | Monitoring-site and grid imputation | `c91_impute.R`, `e91_impute.R` |
| `92` | Training/validation split | `c92_split.R` |

Keep each source's number consistent across tiers where it is used: GEOS is `02`, HRRR is `03`, HMS is `10`, NLCD through TRI use `20–22`, GMTED through population use `30–34`, and spacetime is `40`. Annual sources enter the `annual` merge inputs with one row per site and observation year. Population uses a fixed 2020 snapshot in the static tier. Derived covariates are calculated from locations, dates, or other inputs and can vary over time. The spacetime scripts produce hourly data and therefore enter the hourly merge inputs. The numeric groups do not change the sequential numbering of initialization, modelling, or prediction scripts.

Package-function and test sections use a full 80-character dashed separator, including indentation, followed by a separate descriptive `#` comment. Script stage headings retain their full-width hash separators.

The workspace `devel.R` contains interactive checks and is not a pipeline stage. Archived workflows and standalone historical experiments are outside this naming policy.

The local [`.lintr`](.lintr) checks object and function argument names in this directory for a representation prefix followed by lowercase snake case. Allowed prefixes are `chr`, `int`, `num`, `dbl`, `lgl`, `bin`, `df`, `dt`, `sf`, `list`, `mat`, `tbl`, `db`, `fn`, `date`, `time`, `rast`, `vect`, `recipe`, `rset`, `split`, and `plot`. Bare `x` and `y` are allowed for anonymous iteration callbacks, including nested iterations; the name-based exception also permits these names in assignments. This checks naming syntax; it does not verify runtime classes, the full artifact naming order, or loop iterator names.

Run `lintr::lint_dir("inst/scripts")` from the repository root to check the scripts without executing them. CI runs the same check and fails when lints are found. This directory enables the default linters with the custom naming rule above and disables `object_length_linter` to accommodate descriptive artifact names. The package check, `lintr::lint_package()`, uses the default linters for `R/` and `tests/`, including the default naming style for public functions. It excludes `inst/`; the separate script check covers this directory without including archived workflows.

## Calendar and batches

`initiate_calendar` depends on `config/config.yaml`, supplies dates and years to the download rules, and saves date-chunk metadata. Its script receives the configured start/end dates through `snakemake@params`. Updating the configuration file can schedule initialization even when previous parameter metadata is unavailable. `initiate_batch` expands those dates to UTC hours and writes separate batch definitions for the two domains:

| Domain | Setting | Current batch size | Initialization objects |
| --- | --- | --- | --- |
| AQS observations and training features | `int_config_batch240` | 240 hours (10 days) | `chr_feat_index_tmpl`, `list_feat_index_tmpl`, `list_feat_stamp_tmpl`, `chr_feat_stamp_tmpl` |
| Prediction grid | `int_config_batch24` | 24 hours (one day) | `chr_grid_index_tmpl`, `list_grid_index_tmpl`, `list_grid_stamp_tmpl`, `chr_grid_stamp_tmpl` |

Each set contains the full hourly sequence, grouped hours, start/end boundaries, and batch names, saved as `.qs` files under `output/init/`. Batch names use `YYYYMMDDHHMM_YYYYMMDDHHMM`; the start is inclusive and the end is exclusive. The final batch can be shorter. The configured range, January 1, 2018 through December 31, 2022, covers 43,824 hours, using 183 training batches and 1,826 grid batches. These initialization objects describe the full requested period; training source calculations use the missing-work schedules described below. Observations, indices, and merging use the full batch definitions. Annual sources use reporting years independently of hourly batches. Both TRI scripts request one reporting year per raw dataset with `batch = 1L`; training uses scheduled site subsets and a fixed initial PCA basis, while grid processing applies that basis to the full requested grid. A different grid time-batch size does not require changing the training batch contents or recalculating annual source data for unchanged sites and years.

## Monitoring observations

`c01_aqs.R` reads hourly observations in GMT through `amadeus::process_aqs()` and converts the timestamps to UTC. It downloads and caches the EPA method and qualifier lookup tables under the AQS input directory. Its QC filters require complete site/time/POC identifiers, finite measurements, `Micrograms/cubic meter (LC)` units, FRM/FEM method types, and values within the continuous method's published measurement range. Unknown method limits or qualifiers and most quality-assurance qualifiers are marked for review; null-data qualifiers and other failed checks are excluded. Only rows marked `keep` enter training. The QA qualifiers `V`, `1V`, and `VB` are exempt from the review filter.

Among QC-passing rows, the script selects one parameter occurrence code (POC) per site across the full study period, preferring the most distinct observed hours and breaking ties with the lowest POC. Hours available only from other POCs are discarded. Exact duplicate output rows are removed before checking for unique site-time observations and deriving monitoring locations. Each observation batch is saved beneath `output/train/feat/aqs/`, with paths in `output/train/feat/db_train_obs_aqs_sptmpl.qs`. AQS batches are rewritten in full whenever this script runs, including after changes to QC, POC selection, or the study period. Extending the study period can change the selected POC and introduce new sites; existing batch filenames do not establish that their contents remain current.

## Training schedules

AQS preparation keeps the full `sf_train_sites_sp` and writes two schedules: `list_train_feat_schedule_daily_tmpl` for GEOS/HRRR/HMS and `list_train_feat_schedule_annual_tmpl` for NLCD/NEI/TRI. Tasks contain sites, dates or years, and an output version. Added sites are scheduled for previous periods, and all current sites for added periods. Static sources use the full sites directly.

The state in `output/train/schedule/list_train_feat_schedule_state_tmpl.qs` persists the version, requested sites/dates, and completed baseline. Both `c01_aqs.R` and `c90_merge.R` receive its path through `snakemake@params[["chr_train_feat_schedule_state_tmpl"]]`. The same request retains its version on retry. `c90_merge.R` advances completion only after all covariates and joins succeed and the merged-data manifest is saved. This records covariate completion before the separate imputation and split stages; `c91_impute.R` and `c92_split.R` do not update the state. Changes to the state file's contents alone do not trigger Snakemake rules. This extension workflow assumes existing coordinates, calculation settings, and source definitions remain unchanged.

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

The spacetime scripts use the full configured date range as a fixed trend reference for every batch. They calculate all hours of the dates covered by each batch. Both domains reuse existing Parquet files only when the saved sites and full date range match; otherwise they regenerate all requested batches. Each writes `list_<domain>_feat_spacetime_request_sptmpl.qs` beside its batch files after successful completion. A missing request record also triggers regeneration, including on the first run after introducing grid request tracking. The training and grid merges select matching source-manifest entries by batch name, use observations or grid indices as their respective inputs, and write to `output/<domain>/feat/merge/<start>_<end>/`. Both pass `prefix = FALSE` and `na_omit = FALSE`, then flatten the returned paths into a dataset manifest. `c90_merge.R` saves `output/train/feat/db_train_feat_merge_sptmpl.qs` for monitoring-site imputation; `e90_merge.R` saves `output/grid/feat/db_grid_feat_merge_sptmpl.qs` for grid imputation.

## Training imputation

The preparation order is **merge → impute → split**. `c91_impute.R` collects the full merged monitoring-site dataset from `db_train_feat_merge_sptmpl.qs`. It defines `Sample_Measurement` as the outcome, `site_id` and `time` as identifiers, and all remaining columns except `level` as predictors. Only the predictors enter the dense matrix passed to `beethoven::impute(type = "svd")`. The completed columns replace their counterparts while preserving observed predictor values, identifiers, the outcome, and row order.

Each execution writes a multi-file Parquet dataset under `output/train/feat/impute/run_<unique-id>/`. The script saves that run's paths to `db_train_feat_impute_sptmpl.qs`, the three `chr_train_feat_*var.qs` objects, and the fitted imputer as `list_train_feat_fits.qs`. This single imputation occurs before the site split and therefore includes predictors from both eventual partitions. The saved fit is reused for grid imputation; validation rows need no separate imputation stage.

`c92_split.R` reads the imputed manifest and partitions sites using 20 spatial folds, 100 km square cells in CRS 5070, and seed `20260904`. It randomly selects one fold as validation, giving approximately 95% retained training and 5% validation sites; exact counts depend on block allocation. All hours at a site remain in its assigned partition. The script writes training and validation manifests and geometries under `output/{train,test}/feat/` and `output/{train,test}/sites/`. The `test` artifact names are retained for validation. Both inner and outer CV use only retained training sites; validation outcomes do not select model hyperparameters.

Imputation and split runs write new `run_*/` directories and publish only the current run's files. Reinstall the package after changing `R/impute.R` before dispatching scripts that call `beethoven::impute()`.

## Grid preparation

Grid prediction uses a fixed CONUS sample of up to 100,000 H3 center points. For the configured January 1, 2018 through December 31, 2022 period, 100,000 sites across 43,824 hours produce 4.3824 billion site-hours, with index preparation and covariate merging split into 1,826 daily batches.

`e00_grid.R` retrieves 2025 Census cartographic state boundaries with `tigris::states(cb = TRUE, resolution = "500k", year = 2025)`, retains the contiguous 48 states and District of Columbia, and validates and unions their geometry in WGS84 (EPSG:4326). The resulting generalized boundary is cached as `<chr_config_dir>/conus/sf_conus.gpkg` and reused on subsequent runs.

The script generates all H3 cell IDs within that boundary at `int_grid_res` (currently resolution 8), removes duplicate and missing IDs, and samples up to 100,000 cells without replacement using the fixed R seed `20260904`. The sample size and seed are currently set in the script. Sampling occurs after `polygon_to_cells()` and before conversion to `sf` center points and hourly expansion. It reduces downstream processing but does not shorten the initial CONUS H3 enumeration.

The sampled centers retain EPSG:4326 coordinates and their H3 IDs as `site_id`. `e00_grid.R` saves the geometry as `output/grid/sites/sf_grid_sites_sp.qs` and the `site_id`, `lon`, and `lat` table as `dt_grid_sites_sp.qs` in the same directory. Its rule, `prepare_grid_sites`, has no temporal or model inputs. Extending the date range leaves these spatial objects unchanged. Introducing the new coordinate-table output causes a one-time rerun if that file is absent; the script writes both spatial outputs together.

`e01_grid.R`, dispatched by `prepare_grid_time_sites`, reads that coordinate table and expands the same sites across each initialized 24-hour grid batch. It rewrites `index_<start>_<end>.parquet` files for the full requested period and saves `db_grid_index_sptmpl.qs` under `output/grid/index/`. Only `e90_merge.R` consumes these expanded site-time files. Covariate extraction uses spatial locations and temporal requests separately; the 24-hour grid and 240-hour training batch definitions remain in `a02_batch.R`.

Grid GEOS and HRRR extraction reuse their training-stage variable lists. GMTED defines its own iterator from the seven statistics and configured radii. Grid NLCD depends on the training NLCD schema, and grid TRI depends on the fitted training PCA recipes. NEI uses the same inventory-year mapping in both domains.

Both `e22_tri.R` and `e91_impute.R` use `beethoven::parquet_connect()`, `parquet_reader()`, and `parquet_close()` for file discovery, selected-column streaming, and connection cleanup. The scripts retain their own validation, transformations, SedonaDB writes, and manifest publication. Reinstall `beethoven` after adding or changing these package functions before dispatching the scripts.

`e91_impute.R` reads compressed Parquet through DuckDB and streams decoded Arrow record batches in chunks of at most 50,000 rows, configured by `int_grid_impute_batch` in the rule. It selects the saved training identifier and predictor columns, passes predictors in training order to `beethoven::impute(fit = list_train_feat_fits)`, and preserves identifiers and observed values. The saved training factors are reused without refitting; results do not depend on the row-batch boundaries. Each completed chunk is written with `sedonadb::sd_write_parquet()` as a separate part under `output/grid/feat/impute/run_<unique-id>/`. The script saves `db_grid_feat_impute_sptmpl.qs` only after all chunks finish, referencing only that run. `f01_base.R` reads this imputed manifest before base predictions feed `f02_meta.R`.

Changes to the boundary, resolution, or sampled sites require regenerating the contents of `output/grid/sites/`, `index/`, `feat/`, and `pred/`. This includes cached Parquet data as well as `.qs` manifests, because extraction scripts reuse existing cache files. Downloaded source data, training outputs, and fitted models can be retained when only prediction locations change.

## Spark modelling

The active sequence is `d01_outer.R` → `d02_inner.R` → `d03_base.R` → `d04_meta.R` → `d05_refit.R` → `d06_eval.R`. Base and meta candidate grids are generated inside their respective fitting scripts. Outer CV uses five spatial folds with 100 km cells and no buffer. Each outer analysis set has four inner folds with 100 km cells and a 50 km buffer. All hours at a site use the same membership. The fold scripts use `assert_cv_folds()` to check assessment coverage and disjoint memberships, allowing inner analysis exclusions caused by buffering.

`fit_base` passes `int_base_iter` to `d03_base.R`, which currently overrides it to `3L` and sets `int_base_candidates = 8L`. Its 24 fixed rows are assigned consecutively to the in-memory `list_base_params_grid`. Every assigned candidate is evaluated, and the assignments are reused across every inner and outer fold. Candidate parameters are retained in the nested fitting results; no standalone candidate-grid file is written or consumed. Changing either count requires updating the grouped grid as well. `d04_meta.R` defines its own ten-row grid for one meta learner; `int_meta_iter` is not currently consumed.

| Base learner | Grid rows | Tree depths | Boosting rounds |
| --- | --- | --- | --- |
| `base_001`: deep | 1–8 | `7`, `8` | `200`, `300`, `400`, `600` |
| `base_002`: shallow | 9–16 | `2`, `3`, `4` | `400`, `600` |
| `base_003`: intermediate | 17–24 | `5`, `6` | `300`, `400`, `600` |

| Parameter | Base candidates (`d03_base.R`) | Meta candidates (`d04_meta.R`) |
| --- | --- | --- |
| `max_depth` | `2` through `8`, grouped by learner above | `1`, `2`, `3` |
| `min_child_weight` | `10`, `30`, `100` | `10`, `100` |
| `eta` | `0.05`, `0.075`, `0.1` | `0.05`, `0.1` |
| `num_round` | `200`, `300`, `400`, `600` | `200`, `400` |
| `subsample` | `0.7` | `0.8` |
| `colsample_bytree` | `0.7` | `1` |
| `lambda` | `30` | `10`, `30` |

These tables summarize the values used by explicit candidate rows; they do not define Cartesian products. Each base group tests alternatives for boosting duration, depth, and regularization. The deep group's first candidate uses depth 8, child weight 10, learning rate 0.05, and 400 rounds. The meta grid compares 200- and 400-round fits at depths 1–3, including child weight 100 and lambda 30 for stronger regularization. The scripts define the exact parameter combinations and order.

`d03_base.R` fits each learner's candidates on approximately 25% of the inner analysis rows using `fraction = 0.25` and selects by pooled MAE over all inner assessment observations. It refits the selected parameters on the full outer analysis set, including sites excluded from individual inner analysis folds by buffering, and predicts the outer assessment sites. Stacking those outer predictions produces one OOF row per retained training site-hour and one `base_NNN` column per learner, alongside coordinates, the outcome, and the retained covariates below. The OOF manifest and nested results are saved under `output/train/pred/base/nested/` and `output/model/base/nested/`.

`d04_meta.R` reads that fixed base OOF dataset and evaluates each meta candidate on the same five outer folds. Meta predictors are the base prediction columns, coordinates, and retained covariates. It selects one configuration by pooled outer MAE and saves `list_meta_xgb_fit.qs` with `fit`, `eval`, and selected `params`. Its manifest under `output/train/pred/meta/nested/` retains all `candidate_NNN` prediction columns. `output/eval/meta/nested/dt_meta_xgb_eval.qs` contains the pooled candidate scores and selection flag. These are tuning scores; external validation is evaluated separately.

Both fitting scripts call the exported helpers `count_sites(input, site_id = "site_id")` and `select_best(input, params, yvar, n_obs)`. `count_sites()` returns Parquet observation counts by site. `select_best()` queries candidate prediction files with DuckDB, weights observations equally across unequal folds, checks expected row counts and finite scores, and returns `list(eval, params)`. Ties select the first minimum in grid order. Counts do not independently verify unique site-time keys. The helpers manage their database connections, while fitting loops, paths, and saved result structures remain in the scripts. Reinstall `beethoven` after changing these functions before dispatching jobs.

`d05_refit.R` collects all saved inner candidate evaluations across outer iterations, including candidates that were not selected in an individual iteration. For each learner and candidate configuration, it computes `weighted.mean(mae, n_obs)`, where `n_obs` counts inner assessment site-hours. This gives each assessed site-hour equal weight across the repeated inner assessments. Candidate configurations are evaluated on the same folds. Final selection orders candidates by MAE, then fewer boosting rounds, shallower trees, and lowest candidate ID. The secondary criteria apply only to exact MAE ties; there is no near-tie tolerance. One parameter row is retained per learner in model-template order.

Meta parameters reuse `list_meta_xgb_fit$params`, already selected by pooled outer MAE in `d04_meta.R`. The refit-specific tiebreakers apply only to final base selection; `select_best()` still resolves inner-base and meta ties by grid order. Refitting performs no additional hyperparameter search. Base learners train on all retained training rows using the original predictor columns; the meta learner trains on the complete base OOF dataset. `fit_xgb_spark()` receives a single split with retained training sites as analysis and validation sites as assessment. The final base predictions at validation sites feed the final meta assessment. Validation outcomes are scored by the fitter but never used to select parameters.

Final model metadata and native boosters are saved under `output/model/{base,meta}/refit/`; validation prediction manifests are saved under `output/test/pred/{base,meta}/mean/`. The `mean` names are retained for compatibility: each final learner has one fitted model, so these predictions do not average the CV models. With more base learners, each receives its own final refit and prediction column for the meta learner.

| Current search stage | Fits |
| --- | --- |
| Base inner tuning: 3 learners × 8 candidates × 4 inner folds × 5 outer folds | 480 |
| Base outer refits: 3 learners × 5 outer folds | 15 |
| Meta tuning: 10 candidates × 5 outer folds | 50 |
| Final refits: 3 base learners + 1 meta learner | 4 |
| **Total** | **549** |

`fit_xgb_spark(fraction = ...)` samples analysis rows after splitting by site, using a stable hash of `site_id`, `time`, and `XGB_SEED`. The same keys and seed select the same rows across candidates and Spark partitions. The requested fraction is approximate; actual training-row counts are logged and saved. Every assessment row is retained. Outer base refits, meta CV, and final refits use the default `fraction = 1`. This sampling is separate from XGBoost's per-round `subsample` and does not reduce the initial full-feature assembly. Candidate racing is not implemented; all assigned candidates complete all folds.

The archived [d01_cvbase.R](../archive/R/d01_cvbase.R), [d02_base.R](../archive/R/d02_base.R), and [d03_cvmeta.R](../archive/R/d03_cvmeta.R) have no producer rules, and active meta, refit, evaluation, and grid prediction no longer depend on their legacy artifacts.

`fit_xgb_spark()` fits one model per supplied candidate/learner and fold, saves a native booster, and predicts assessment sites. It materializes fold predictions, stacks them per candidate/learner, and joins the resulting columns by `site_id` and `time`. Its intermediate prediction directory appends `_by_model` to the requested output path. The returned list contains `pred`, `eval`, and `model`; the metadata uses `rset` to identify candidates or learners. Model metadata also saves `fraction` and `train_seed`, with the actual `n_train` count in each model-index row.

`predict_xgb_spark()` reloads native models and assembles predictors in saved order. It supports averaging multiple fold models within a learner, but the current grid rules supply final refit metadata with one model per learner. Base grid predictions feed meta grid prediction. Dense feature vectors preserve explicit zeros, grid inputs need no outcome column, and prediction ignores the optional fitting row limit. The helper reads the complete feature manifest; 24-hour preparation batches do not create separate prediction jobs.

Models use CPU histogram training (`hist`), objective `reg:squarederror`, and estimator evaluation metric `rmse`; script-level hyperparameter selection uses pooled MAE. An explicit `params` data frame has one row per supplied candidate/learner and the seven columns listed above. It is checked before Spark connects. Cluster connection details, executor settings, worker limits, and thread validation are documented under [Spark runtime settings](../../config/README.md#spark-runtime-settings).

### Covariate passthrough

`d03_base.R` passes these 16 predictor names to `fit_xgb_spark(passthrough = ...)`, retaining the selection used by the archived base script:

| Group | Columns retained beside base predictions |
| --- | --- |
| Time | `tm_diurnal_sin_1`, `tm_diurnal_cos_1`, `tm_annual_sin_1`, `tm_annual_cos_1` |
| HMS smoke | `light_00000`, `medium_00000`, `heavy_00000` |
| GEOS-CF composition | `pm25_rh35_gcc_0`, `co_0` |
| HRRR mixing and transport | `hpbl_sfc_0`, `ugrd_10magl_0`, `vgrd_10magl_0`, `fricv_sfc_0` |
| HRRR humidity, temperature, and precipitation | `rh_2magl_0`, `tmp_2magl_0`, `apcp_sfc_0` |

Passthrough does not restrict the base fitting predictors. The helper joins these columns once onto the combined base OOF output before writing it, and records the selection in model metadata. Base grid prediction defaults to `models$passthrough` and carries the same columns through its existing prediction write, without an extra merge script or duplicate merged prediction dataset.

`d04_meta.R` derives its predictors from the nested base OOF schema, excluding identifiers and the response. With the current single base learner, this gives 19 predictors: `base_001`, 16 covariates, and `lon`/`lat`. Each additional base learner adds one prediction column. The expanded GEOS suite and annual covariates enter base fitting through the merged feature schema; adding base features does not automatically add them to the passthrough set. Meta fitting leaves passthrough at its default `NULL`: the covariates are used as predictors but are not retained in the meta prediction output.

## Evaluation and plots

`fit_evaluation` dispatches `d06_eval.R` to score validation predictions already written by `fit_refit`. It reads the validation split, final model metadata, and base/meta prediction manifests, then checks site-time coverage and joins observations by key. It performs no imputation, fitting, or prediction. QS/CSV tables under `output/test/eval/{base,meta}/` contain per-learner and equal-weight ensemble RMSE, MAE, bias, R² (`1 - SSE/SST`), site counts, and valid/missing pair counts. These metrics use sites withheld from learner training and hyperparameter selection; predictor imputation was performed once before the split as described above.

[g01_plot.smk](../rules/g01_plot.smk) dispatches plotting through Snakemake. The current `rule all` requests nested base/meta fitting results, validation predictions and metrics, all three site maps, and the validation evaluation plot. Their dependencies include `fit_refit`. Grid prediction and grid plots require explicit targets. Each script uses named Snakemake inputs and outputs. Static plots use `ggplot2::ggsave()` with `ragg::agg_png`; both animations use `gganimate` and `gifski`. All six plotting rules declare `plot_slot=1`; `run.sh` supplies one slot so they run one at a time.

| Rule | Script | Files under `output/plots/` |
| --- | --- | --- |
| `plot_sites` | `g01_sites.R` | `gg_train_sites_hours_sp.png`, `gg_train_sites_split_sp.png`, `gg_train_sites_outer_cv_sp.png` |
| `plot_evaluation` | `g02_eval.R` | `gg_test_meta_mean_observed.png` |
| `plot_maps` | `g03_map.R` | `gg_grid_meta_mean.png`, `gg_grid_meta_members.png` |
| `plot_timeseries` | `g04_time.R` | `gg_grid_meta_timeseries.png` |
| `plot_daliy_animation` | `g05_daily.R` | `gg_grid_meta_daily.gif` |
| `plot_hourly_animation` | `g06_hourly.R` | `gg_grid_meta_hourly.gif` |

`g01_sites.R` maps AQS sites colored by `COUNT(DISTINCT time)` from the full merged covariate manifest. It includes both training and withheld sites before splitting, retains hours with missing covariates for later imputation, and assigns zero to sites absent from the merged rows. SedonaDB aggregates before collecting one row per site. This map uses a continuous Viridis scale and CONUS state boundaries in EPSG:5070. A second map reads the saved training/test site geometries and shows training sites as blue circles and test sites as orange triangles. A third map reads `list_outer_cv_idx.qs` and shows one panel per outer fold, with analysis and assessment sites distinguished by color and shape and their counts in the panel labels. All three maps are included in the default targets and have no model-fitting dependencies.

`d01_outer.R` supplies the plot's outer-fold indices through `cv_outer`. It partitions retained training sites into five spatial folds using 100 km square cells, no buffer, and seed `20260904`, and checks complete, disjoint coverage. Its parameters and site indices are saved under `output/cv/outer/` and feed the active nested base/meta workflow.

`d02_inner.R` runs through `cv_inner`, consuming those outer artifacts and the retained training-site geometry. With seed `20260905`, it creates four inner folds within each outer analysis set using the same 100 km cells and a 50 km buffer. Both scripts validate memberships with `beethoven::assert_cv_folds()`; inner validation allows buffered analysis exclusions while requiring assessment coverage exactly once. The nested list is saved as `output/cv/inner/list_inner_cv_idx.qs` and is included in `rule all`.

`g02_eval.R` reads the withheld meta prediction manifest, the withheld feature manifest containing observed outcomes, model metadata, and `dt_test_eval_meta.qs`. It joins predictions to observations by `site_id` and `time` in SedonaDB and plots up to 5,000 sampled site-hours per meta learner. Density coloring uses up to 30 nearest neighbours, reduced for small samples. The scatter sample is shared across learners; facet metrics come directly from the full validation-set evaluation in `d06_eval.R`. Plotting therefore waits for `fit_evaluation` and has no grid-prediction dependency.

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
