# Pipeline scripts

[Back to the project README](../../README.md)

These R scripts implement the stages dispatched by the [Snakemake rules](../rules/README.md). Inputs and outputs use the [artifact conventions](../../output/README.md); runtime settings are described in the [configuration guide](../../config/README.md). Unless a link points elsewhere, paths and shell commands in this guide are relative to the repository root.

- [Script catalog](#script-catalog)
- [Script naming](#script-naming)
- [Calendar and batches](#calendar-and-batches)
- [Monitoring observations](#monitoring-observations)
- [Covariates](#covariates)
- [Grid preparation](#grid-preparation)
- [Spark modelling](#spark-modelling)
- [Evaluation and plots](#evaluation-and-plots)

## Script catalog

| Script | Purpose |
| --- | --- |
| [a01_calendar.R](a01_calendar.R) | Generate dates, years, and date chunks |
| [a02_batch.R](a02_batch.R) | Generate UTC hourly batches and boundaries |
| [b01_aqs.R](b01_aqs.R) | Download hourly AQS observations |
| [b02_geos.R](b02_geos.R) | Download hourly GEOS-CF collections |
| [b03_hrrr.R](b03_hrrr.R) | Download hourly HRRR f00/f01 surface files |
| [b10_hms.R](b10_hms.R) | Download daily HMS smoke polygons |
| [b30_gmted.R](b30_gmted.R) | Download seven GMTED elevation statistics |
| [b31_koppengeiger.R](b31_koppengeiger.R) | Download Koppen-Geiger climate classes |
| [b32_ecoregions.R](b32_ecoregions.R) | Download EPA Level III ecoregion shapefiles |
| [b33_groads.R](b33_groads.R) | Download Americas roads geodatabase |
| [b34_population.R](b34_population.R) | Download 2020 population-density GeoTIFF |
| [c01_aqs.R](c01_aqs.R) | Prepare hourly monitoring-site observations |
| [c02_geos.R](c02_geos.R) | Extract and join GEOS-CF Parquet batches |
| [c03_hrrr.R](c03_hrrr.R) | Extract and join HRRR variables by time batch |
| [c10_hms.R](c10_hms.R) | Write daily HMS Parquet batches |
| [c30_gmted.R](c30_gmted.R) | Extract GMTED statistics across buffers |
| [c31_koppengeiger.R](c31_koppengeiger.R) | Calculate spatial climate-class covariates |
| [c32_ecoregions.R](c32_ecoregions.R) | Calculate spatial ecoregion covariates |
| [c33_groads.R](c33_groads.R) | Calculate and merge roads covariates by buffer |
| [c34_population.R](c34_population.R) | Calculate and merge population by buffer |
| [c40_spacetime.R](c40_spacetime.R) | Derive monitoring-site spacetime covariates |
| [c99_merge.R](c99_merge.R) | Merge features to Parquet |
| [d01_cvbase.R](d01_cvbase.R) | Generate base spatial CV indices |
| [d02_base.R](d02_base.R) | Fit Spark XGBoost base learners |
| [d03_cvmeta.R](d03_cvmeta.R) | Generate meta spatial CV indices |
| [d04_meta.R](d04_meta.R) | Fit Spark XGBoost meta learners |
| [e01_grid.R](e01_grid.R) | Sample CONUS H3 sites and write index batches |
| [e02_geos.R](e02_geos.R) | Extract and join grid GEOS-CF Parquet batches |
| [e03_hrrr.R](e03_hrrr.R) | Extract and join grid HRRR variables |
| [e10_hms.R](e10_hms.R) | Extract daily grid HMS covariates |
| [e30_gmted.R](e30_gmted.R) | Extract grid elevation statistics by buffer |
| [e31_koppengeiger.R](e31_koppengeiger.R) | Calculate grid climate-class covariates |
| [e32_ecoregions.R](e32_ecoregions.R) | Calculate grid ecoregion covariates |
| [e33_groads.R](e33_groads.R) | Calculate grid roads covariates by buffer |
| [e34_population.R](e34_population.R) | Calculate grid population by buffer |
| [e40_spacetime.R](e40_spacetime.R) | Derive grid spacetime covariates |
| [e99_merge.R](e99_merge.R) | Merge grid covariates to Parquet |
| [f01_base.R](f01_base.R) | Predict saved base models at grid sites |
| [f02_meta.R](f02_meta.R) | Predict saved meta models at grid sites |
| [g01_eval.R](g01_eval.R) | Evaluate and plot training OOF predictions |
| [g02_map.R](g02_map.R) | Map grid predictions |
| [g03_time.R](g03_time.R) | Plot prediction time series |
| [g04_gif.R](g04_gif.R) | Animate daily ensemble predictions at all grid sites |

## Script naming

Script letters identify workflow tiers: `a` initialization, `b` downloads, `c` monitoring-site calculations, `d` modelling, `e` grid preparation, `f` prediction, and `g` evaluation and plots. Each tier has a corresponding rule file under `inst/rules/`. Within the `b`, `c`, and `e` tiers, numeric ranges group scripts as follows:

| Script numbers | Group | Examples |
| --- | --- | --- |
| `00–09` | Hourly data and hourly index preparation | `b01_aqs.R`, `c02_geos.R`, `c03_hrrr.R`, `e01_grid.R` |
| `10–19` | Daily data | `b10_hms.R`, `c10_hms.R`, `e10_hms.R` |
| `20–29` | Annual data | Planned: NLCD (`20`), NEI (`21`), and TRI (`22`). |
| `30–39` | Static data | `b30_gmted.R`, `b31_koppengeiger.R`, `b32_ecoregions.R`, `b33_groads.R`, `b34_population.R` |
| `40–49` | Derived covariates | `c40_spacetime.R`, `e40_spacetime.R` |
| `99` | Merge | `c99_merge.R`, `e99_merge.R` |

Keep each source's number consistent across tiers where it is used: GEOS is `02`, HRRR is `03`, HMS is `10`, GMTED through population use `30–34`, and spacetime is `40`. The planned annual tier will expand NLCD and NEI to yearly values and include annual TRI data; annual rules are not yet implemented. Population currently uses a fixed 2020 snapshot in the static tier. Derived covariates are calculated from locations, dates, or other inputs and can vary over time. The spacetime scripts produce hourly data and therefore enter the hourly merge inputs. The numeric groups do not change the sequential numbering of initialization, modelling, or prediction scripts.

The workspace `devel.R` contains interactive checks and is not a pipeline stage. Archived workflows and standalone historical experiments are outside this naming policy.

## Calendar and batches

`initiate_calendar` supplies dates and years to the download rules and also saves date-chunk metadata. `initiate_batch` expands those dates to UTC hours and groups them using `int_config_batchhours`. It writes the full hourly index (`chr_init_index_tmpl`), grouped hours (`list_init_index_tmpl`), start/end boundaries (`list_init_stamp_tmpl`), and batch names (`chr_init_stamp_tmpl`). Batch names use `YYYYMMDDHHMM_YYYYMMDDHHMM`; the start is inclusive and the end is exclusive. The final batch can be shorter. AQS observations, grid indices, covariate extraction, and final merges share these batch definitions.

## Monitoring observations

`c01_aqs.R` reads hourly observations in GMT through `amadeus::process_aqs()` and converts the timestamps to UTC. It downloads and caches the EPA method and qualifier lookup tables under the AQS input directory. Its QC filters require complete site/time/POC identifiers, finite measurements, `Micrograms/cubic meter (LC)` units, FRM/FEM method types, and values within the continuous method's published measurement range. Unknown method limits or qualifiers and most quality-assurance qualifiers are marked for review; null-data qualifiers and other failed checks are excluded. Only rows marked `keep` enter training. The QA qualifiers `V`, `1V`, and `VB` are exempt from the review filter.

Among QC-passing rows, the script selects one parameter occurrence code (POC) per site across the full study period, preferring the most distinct observed hours and breaking ties with the lowest POC. Hours available only from other POCs are discarded. Exact duplicate output rows are removed before checking for unique site-time observations and deriving monitoring locations. Each observation batch is saved beneath `output/train/feat/aqs/`, with paths in `output/train/feat/db_train_obs_aqs_sptmpl.qs`. Existing batch files are reused, so regenerate them after changing QC or POC selection and rerun the affected downstream stages.

## Covariates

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

The `c30_gmted.R` through `c34_population.R` scripts calculate static covariates at the monitoring sites. Their outputs enter the `static` list in `c99_merge.R`, matching observations by `site_id`.

| Script | Calculation | Rule output under `output/train/feat/` |
| --- | --- | --- |
| `c30_gmted.R` | Seven elevation statistics at each configured buffer radius | `db_train_feat_gmted_sp.qs` |
| `c31_koppengeiger.R` | Climate-class indicators at site locations | `db_train_feat_koppengeiger_sp.parquet` |
| `c32_ecoregions.R` | Ecoregion covariates at site locations | `db_train_feat_ecoregions_sp.parquet` |
| `c33_groads.R` | Roads covariates at each configured buffer radius | `db_train_feat_groads_sp.parquet` |
| `c34_population.R` | Population density from the fixed 2020 raster at each configured buffer radius | `db_train_feat_population_sp.parquet` |

GMTED writes a cache file for each statistic/radius combination, reuses existing files, and joins the selected files by `site_id` into `output/train/feat/gmted/join/`. gRoads and population combine their radius-specific tables with `beethoven::reduce_merge()` using `all.x = TRUE` and `all.y = TRUE`. Koppen-Geiger, ecoregions, and gRoads remove the descriptive metadata column before saving. The four single-file writers use their declared `snakemake@output` paths and do not create additional `.qs` manifests.

The `e30_gmted.R` through `e34_population.R` scripts calculate the same static sources at H3 center points, using the configured buffer radii where applicable. All five `db_grid_feat_<source>_sp.parquet` outputs pass directly into the `static` list in `e99_merge.R`. Grid GMTED reuses its statistic/radius cache files under `output/grid/feat/gmted/`, reads them as tables, and joins them by `site_id` with `beethoven::reduce_merge()` before writing `db_grid_feat_gmted_sp.parquet`. Training GMTED retains its joined-file manifest.

### GEOS-CF

`b02_geos.R` downloads GEOS-CF into `<chr_config_dir>/geos/<collection>/`. Both extraction scripts read those same collection directories, which contain `.nc4` files directly, without a `data_files` subdirectory. Filenames follow `GEOS-CF.v01.rpl.<collection>.<YYYYMMDD>_<HHMM>z.nc4`; the hourly-average collections use timestamps from `0030` through `2330`.

Training and grid extraction currently retain the same GEOS-CF variables:

| Collection | Active variables |
| --- | --- |
| `aqc_tavg_1hr_g1440x721_v1` | `CO`, `NO2` |
| `chm_tavg_1hr_g1440x721_v1` | `PM25_RH35_GCC` |

This selection retains total PM2.5 and two combustion-related gases. The active variable lists live in `c02_geos.R` and `e02_geos.R`; keep them aligned when changing the feature set. Downloads retrieve the complete files for both collections.

Both GEOS extraction scripts iterate over the initialized time batches. Each variable is extracted with `radius = 0` into `output/<domain>/feat/geos/raw/`, then `join_variables()` combines the active variables by `site_id`, `time`, and `level` under `geos/join/<start>_<end>/`. Each source manifest stores the joined paths by batch name. Extraction receives the batch's date range and hourly batch length; source collection directories and files remain required when reusing extraction caches.

### HMS and GDAL

GEOS and HMS scripts in both domains load the Conda environment's `libgdal.so.39` before extraction. HMS derives the unique dates in each hourly batch and extracts daily smoke covariates for that date range.

### HRRR

The HRRR download rule calls `b03_hrrr.R` for CONUS `2d surface` files, covering all 24 hourly cycles and forecast hours `f00` and `f01`. Files are saved beneath `<chr_config_dir>/hrrr/conus/`. Both `c03_hrrr.R` and `e03_hrrr.R` currently extract 2-meter air temperature from `f00` and one-hour total precipitation from `f01`, using `radius = 0`; other candidate variables remain commented in the scripts. They pass full metadata `layer_name` strings to `process_hrrr()` and set `GDAL_DATA` and `GRIB_RESOURCE_DIR` to the named Conda environment's GDAL data directory.

HRRR extraction writes one cache file per variable and initialized time batch under `output/<domain>/feat/hrrr/raw/`, reusing existing files. Source dates are shifted by the forecast lead so the first valid `f01` hour can read the preceding day's cycle; extracted rows are then restricted to the batch's UTC hours. Each script joins the active variable files by `site_id` and `time` under `hrrr/join/<start>_<end>/` and saves a named list of batch paths.

### Spacetime and feature merging

Both feature merges pass GEOS, HRRR, and derived spacetime covariates as hourly data, HMS as daily data, and all five static sources to `amadeusdb::join_covariates()`.

The spacetime scripts use the full configured date range as a fixed trend reference for every batch. They calculate all hours of the dates covered by each batch and reuse existing Parquet files. The training and grid merges select matching source-manifest entries by batch name, use observations or grid indices as their respective inputs, and write to `output/<domain>/feat/merge/<start>_<end>/`. Both pass `prefix = FALSE` and `na_omit = FALSE`, then flatten the returned paths into a final dataset manifest.

## Grid preparation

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

`predict_xgb_spark()` reloads the native fold models and assembles predictors in the saved order. Each fold appends predictions to the same rows; fold averages are calculated row by row, retaining one `base_NNN` or `meta_NNN` column per learner. Prediction flows from input partitions to Parquet output without caching the full dense grid or shuffling rows to aggregate and join learner results. This avoids spilling the expanded grid to Spark workers' local scratch disks. Base grid predictions feed the meta grid prediction step. Feature assembly uses dense vectors to preserve explicit zeros. Grid prediction does not require the outcome column and ignores the optional fitting row limit.

Models use CPU histogram training (`hist`), objective `reg:squarederror`, and evaluation metric `rmse`. An explicit `params` data frame must have one row per learner and the columns `num_round`, `max_depth`, `eta`, `min_child_weight`, `subsample`, `colsample_bytree`, and `lambda`; it is checked before Spark connects. Without it, the helper uses depth 8, learning rate 0.1, minimum child weight 1, row/column sampling fractions 0.8, L2 regularization 1, and the configured boosting rounds. The stored `normalize` and `metric` fields in the common parameter list are not passed into this helper.

Cluster connection details, executor settings, worker limits, and thread validation are documented under [Spark runtime settings](../../config/README.md#spark-runtime-settings).

## Evaluation and plots

[g01_plot.smk](../rules/g01_plot.smk) dispatches the plotting scripts through Snakemake. Each script reads its named `snakemake@input` entries and writes to its named `snakemake@output` entries. Static plots use `ggplot2::ggsave()` with `ragg::agg_png`; the daily animation uses `gganimate` and `gifski`.

| Rule | Script | Files under `output/plots/` |
| --- | --- | --- |
| `plot_evaluation` | `g01_eval.R` | `gg_train_meta_oof_observed.png` |
| `plot_maps` | `g02_map.R` | `gg_grid_meta_mean.png`, `gg_grid_meta_members.png` |
| `plot_timeseries` | `g03_time.R` | `gg_grid_meta_timeseries.png` |
| `plot_animation` | `g04_gif.R` | `gg_grid_meta_daily.gif` |

`g01_eval.R` reads the OOF meta prediction manifest and model metadata. It takes learner names from `list_meta_xgb_model$index$prediction`, calculates RMSE, MAE, and bias over the OOF data in SedonaDB, and plots up to 5,000 sampled site-hours per learner with 30-nearest-neighbour density coloring. The scatter sample is shared across learners; the metrics use the full OOF data. Evaluation depends on training predictions and model metadata, so it can run before grid prediction finishes.

`g02_map.R` reads the grid-site geometry and meta prediction manifest, then calculates time-averaged predictions by site in SedonaDB. It plots the mean across learners and a separate panel for each learner. `g03_time.R` reads the same prediction manifest and plots hourly ensemble means at three selected H3 sites, breaking lines across missing hours. Both scripts select the same three sites using an ordered site list and seed `20261117`; the maps label those sites A, B, and C. They discover the available `meta_NNN` columns from the Parquet schema, so the learner count follows the saved predictions.

The rules currently declare fixed PNG filenames. Re-running a plot rule replaces its corresponding PNG files; the scripts do not append timestamps.

### Animated grid maps

`plot_animation` runs `g04_gif.R` and writes `output/plots/gg_grid_meta_daily.gif`.
It creates one frame per UTC day across the available prediction period, using
all grid sites. Each value is the daily mean of the hourly ensemble predictions;
an hour contributes only when every meta learner has a finite prediction.
Missing sites and days appear grey. Map extent and colour limits are fixed.

Plot dimensions and playback speed are set inside the script, like the other
plotting scripts. A 730-day study period plays for 73 seconds at 10 frames per
second. SedonaDB calculates daily means before they are collected into R and
joined to projected coordinate columns. `gganimate::transition_manual(day)`
creates discrete daily frames, and `gifski_renderer()` writes the GIF. The
animation requires `gganimate`, `gifski`, `png`, and `ragg`. The complete daily
plotting table is held in memory (73 million site-days for 100,000 sites across
730 days), so rendering needs substantially more memory than a single map.
The rule is an explicit target and does not change the current default workflow
endpoint.
