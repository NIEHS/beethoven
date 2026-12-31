# Configuration and execution

[Back to the project README](../README.md)

Run commands from the repository root. The [pipeline rules](../inst/rules/README.md) define dependencies, and the [workflow environment guide](../inst/conda/README.md) describes the required Conda environment and restoration steps.

## Workflow settings

Use [config.yaml](config.yaml) as the source of truth for run configuration and workload sizing.

| Setting | Current value | Use |
| --- | --- | --- |
| `chr_config_daterange` | `2018-01-01` through `2022-12-31` | Inclusive dates for downloading and processing data. |
| `chr_config_dir` | `beethoven/beethoven/input/` | Shared source-data and boundary-cache root, resolved relative to `$HOME` by the rules. GEOS extraction reads its collection subdirectories beneath this root; the CONUS boundary is cached under `conus/`. |
| `int_config_batch240` | `240` | Consecutive UTC hours per AQS/training feature batch (10 days). |
| `int_config_batch24` | `24` | Consecutive UTC hours per grid index, extraction, and merge batch (one day). |
| `int_config_radii` | `1000`, `5000`, `10000` | Buffer radii in meters for NLCD, GMTED, gRoads, and population; exponential decay ranges for TRI. NEI uses county totals without a radius, and HMS explicitly passes `radius = 0`. |
| `int_base_iter` | `10` | Learner count passed by `fit_base`; currently overridden to `3L` in `d03_base.R` for the grouped candidate search. |
| `int_meta_iter` | `5` | Reserved configured count; currently unused by `d04_meta.R`, which tunes one meta learner. |
| `int_grid_res` | `8` | H3 resolution used to generate CONUS cells before development sampling. |

Both batch sizes use an inclusive start and exclusive end in UTC, with a shorter final batch if needed. The configured range covers 43,824 hours, producing 183 training batches and 1,826 grid batches. These describe the full requested period; the training calculation schedules can contain smaller site subsets or fewer tasks after completed work is accounted for. Separate `*_feat_*` and `*_grid_*` initialization objects preserve the common study period while allowing different batch sizes. Changing a batch size requires reviewing the affected domain's temporal caches and manifests; training source manifests can regroup completed tasks under new batch labels.

`initiate_calendar` declares `config/config.yaml` as an input and passes its start/end dates to the R script through `params`. An updated configuration file can therefore trigger calendar initialization and downstream rules even when the previous parameter metadata is missing. This applies to edits anywhere in the YAML, including settings unrelated to dates. A scheduled rule still uses its own task records and cache checks to decide which calculations to perform.

`prepare_grid_sites` (`e00_grid.R`) has no calendar or configuration-file input; it tracks the relevant `chr_config_dir` and `int_grid_res` values through parameters. Date-range and temporal-batch changes therefore leave the spatial grid unchanged. `prepare_grid_time_sites` (`e01_grid.R`) combines its saved coordinate table with the initialized 24-hour batches and rewrites the full requested index for merging.

Annual NLCD, NEI, and TRI extraction is separate from hourly batching. Training TRI calls `amadeusdb::sedona_tri()` for each unfinished annual task using its scheduled site subset. Grid TRI passes the full fixed grid and configured years. Both use `batch = 1L` for one reporting year per raw output dataset. Training fits its initial PCA basis jointly across the initial sites and years, then applies that saved basis to later tasks; grid TRI applies the same recipes across its requested site-year rows. TRI passes `int_config_radii` as `decay_range`, with the default threshold considering facilities within five times each range (5, 25, and 50 km), and `radius = 0L` leaves the locations unbuffered. See [annual sources](../inst/scripts/README.md#annual-sources) for inventory mapping and PCA behavior.

The active model workflow uses five outer folds, four inner folds per outer analysis set, and a separate validation split. `c92_split.R` selects one of 20 spatial folds for approximately 5% validation sites, using 100 km cells and seed `20260904`. `d01_outer.R` uses 100 km outer cells without buffering; `d02_inner.R` uses a 50 km inner buffer. These settings and seeds are defined in the scripts, not in YAML. Imputation occurs once before the split in `c91_impute.R`, using predictors but excluding the outcome.

`fit_base` passes `int_base_iter` to `d03_base.R`, which overrides the count to three learners and sets `int_base_candidates = 8L`. Its 24 fixed grid rows are assigned consecutively: rows 1–8 to deep `base_001`, 9–16 to shallow `base_002`, and 17–24 to intermediate `base_003`. Every assigned candidate is evaluated on the same saved folds. Changing the learner count or candidates per learner requires updating the grouped grid as well. Changes to the configured `int_base_iter` are tracked even while overridden. `d04_meta.R` evaluates ten fixed configurations for one meta learner on the outer folds and does not read `int_meta_iter`.

Inner base fitting passes `fraction = 0.25` to `fit_xgb_spark()`, retaining approximately 25% of each inner analysis set's rows. Selection uses stable `site_id`, `time`, and `XGB_SEED` values, so candidates share the same sampled rows within each fold. Every assessment row is retained. Outer base refits, meta CV, and final refits use the default `fraction = 1`. This argument is set in the script and is separate from XGBoost's per-round `subsample` parameter and the global `XGB_MAX_ROWS` limit.

The current workload is 480 inner base fits, 15 outer base refits, 50 meta CV fits, and four final fits, totaling 549. `d05_refit.R` selects each base learner's final parameters using saved inner-CV MAEs weighted by assessment observation counts across outer iterations. Exact ties favor fewer rounds, shallower trees, then the lowest candidate ID. Meta parameters reuse the selection saved by `d04_meta.R`; its ties follow grid order. Refitting performs no additional hyperparameter search. See [Spark modelling](../inst/scripts/README.md#spark-modelling) for grids, selection, and final fitting. Animation windows remain defined in `g05_daily.R` and `g06_hourly.R`.

## SLURM launcher

[run.sh](../run.sh) enables both `--use-apptainer` and `--use-conda`. All current script rules declare the named Conda environment `beethoven`; none selects a container image.

The default targets cover training preparation, base/meta fitting, withheld-site evaluation, the site-hours map, and the evaluation plot. Grid stages require explicit targets such as `prepare_grid_feat_impute`, `predict_grid_meta`, or the grid [plotting rules](../inst/rules/README.md#rules-and-outputs). Grid imputation applies the saved training fit in chunks of at most 50,000 rows; adjust `params.int_grid_impute_batch` in `inst/rules/e01_grid.smk` to change that memory bound without changing temporal extraction batches.

`run.sh` requests one SLURM allocation on the `normal` partition with 100 CPUs and 500 GB of memory. Logs are written to `slurm/beethoven_<jobid>.out` and `.err`. The Snakemake core limit comes from the first script argument, then `SLURM_CPUS_PER_TASK`, then a fallback of `1`. The launcher does not request GPUs or pass `--nv`. Spark fitting connects from this allocation to the separately configured cluster, whose executor settings are independent of the launcher allocation.

The launcher passes Snakemake's `--keep-going`: independent eligible rules can continue after a failure, while rules requiring the failed output remain blocked. To inspect the planned work with the same workflow options without running jobs:

```bash
snakemake --dry-run --cores 100 --keep-going --resources plot_slot=1 \
    --use-conda --use-apptainer -p
```

Snakemake tracks declared manifests, not the Parquet paths stored inside them. After processing the full AQS request, `c01_aqs.R` compares its sites and dates with the last completed baseline. It schedules added sites over previous periods and all current sites over added periods, using daily/hourly and annual profiles. AQS observation batches are rewritten in full. Static covariates regenerate for the full site set when dispatched, and spacetime in both domains regenerates when its site set or full date range changes. Review [tracking and referenced data](../output/README.md#tracking-and-referenced-data) when extending the study, rebuilding pruned caches, or changing the covariate selection.

An unchanged request retains its output version after interruption. Each temporal source uses `task_read()` to skip tasks whose saved request matches and whose recorded files exist and are nonempty; `task_save()` records completion after the task's outputs are written. The shared completed baseline advances only after `c90_merge.R` succeeds. Monitoring-site imputation runs in `c91_impute.R`, followed by the site split in `c92_split.R`; a failure in either leaves the completed merge and scheduling baseline available for retry. If Snakemake reports incomplete outputs after cancellation, add `--rerun-incomplete` to its command for the restart; `run.sh` does not currently include this flag. Task records check metadata and file presence, not complete site/time coverage or file readability. HRRR's unfinished tasks reuse raw files by existence, so an interrupted raw-file write needs checking before reuse.

All six plotting rules declare `resources: plot_slot=1`, and `run.sh` supplies `--resources plot_slot=1`. This permits one plotting job at a time without imposing an order or blocking unrelated rules. It does not allocate memory or limit a plot's CPU threads. Direct Snakemake invocations need the same resource flag to enforce this limit.

## Spark runtime settings

The fitting scripts (`d03_base.R`, `d04_meta.R`, `d05_refit.R`) and grid prediction scripts (`f01_base.R`, `f02_meta.R`) read `input/.hidden/chr_spark_local.txt` and `input/.hidden/chr_spark_home.txt` directly to connect to an existing Spark cluster; these paths are not currently declared as rule inputs or parameters. `run.sh` does not start Spark. `d06_eval.R` evaluates saved predictions without a Spark connection. `XGBOOST_JARS`, when set, supplies JAR paths; otherwise Spark requests `XGBOOST_MAVEN_PACKAGE`.

| Spark setting | Current value or default | Use |
| --- | --- | --- |
| `SPARK_CORES_MAX` | `64` by default and in all three fitting scripts | Maximum cores requested for the Spark application. |
| `SPARK_EXECUTOR_CORES` | `2` | Executor cores, read by the shared helper. |
| `SPARK_EXECUTOR_MEMORY` | `2g` by default; all three fitting scripts set `4g` | Memory per executor. |
| `SPARK_SHUFFLE_PARTITIONS` | `32` by default; all three fitting scripts set `128` | Spark SQL shuffle partitions. |
| `XGB_NUM_WORKERS` | Maximum cores divided by executor cores, rounded down, with a minimum of 1; all three fitting scripts set `32` | XGBoost workers. |
| `XGB_NTHREAD` | Executor cores (`2` by default) | Threads per XGBoost worker; also sets `spark.task.cpus`. |
| `XGBOOST_MAVEN_PACKAGE` | `ml.dmlc:xgboost4j-spark_2.13:3.4.0` | Package requested when `XGBOOST_JARS` is unset. |
| `XGB_NUM_ROUND` | Helper default `50` | Fallback when no parameter grid is supplied. All three fitting scripts supply each selected or candidate row's `params$num_round`. |
| `XGB_SEED` | `20260904` | XGBoost estimator seed and stable training-row sampling seed for `fraction`; spatial CV uses separate R seeds. |
| `XGB_MAX_ROWS` | `0` | Optional global SQL row limit before fold splitting; zero disables this limit. Inner training-row sampling is controlled separately by `fraction`. |

Both grid prediction scripts set `SPARK_CORES_MAX = 256` and `SPARK_EXECUTOR_MEMORY = "8g"`. They use the final refit metadata and therefore wait for `fit_refit` to complete. Grid preparation can overlap model fitting, and grid prediction can overlap validation evaluation after refitting; resource availability still limits concurrent work.

`fit_xgb_spark()` and `predict_xgb_spark()` both request an 8 GiB driver heap through `sparklyr.shell.driver-memory` before connecting. This setting is separate from `SPARK_EXECUTOR_MEMORY`, which controls memory per executor, and from the total Slurm memory allocation. Prediction evaluates the chained fold models when writing Parquet; large ensembles still require driver memory for task serialization. Reinstall `beethoven` after changing these function settings so pipeline jobs use the updated package.

`spark_environment()` reads the settings into a list used by `fit_xgb_spark()` and `predict_xgb_spark()`. Worker and thread overrides are applied to the estimator. Validation requires executor cores not to exceed maximum cores and threads per worker not to exceed executor cores. Worker count must fit the whole task slots available within whole executors: `(max_cores %/% executor_cores) * (executor_cores %/% worker_threads)`.

For cross-validation, model fitting, and prediction behavior, see [Spark modelling](../inst/scripts/README.md#spark-modelling).

## Local worker pools

GEOS-CF, HRRR, and HMS downloads each start 33 local mirai workers and call their respective `amadeus` download functions directly. The three pools can total 99 workers if their rules run concurrently, in addition to AQS and the parent processes. Each script sets `rate_limit = 2 / int_ndaemons`; the current `amadeus` runner multiplies this interval by the daemon count, giving each worker a nominal two-second request interval. The combined nominal rate is therefore 16.5 requests per second per pool, subject to transfer duration and throttle bursts.

GMTED starts seven local mirai workers, one per requested statistic, with the downloader's default rate limit. The other four static download scripts do not start worker pools. Training HRRR declares `threads: 64` and sizes its mirai pool from `snakemake@threads`, allowing Snakemake to scale it down. It starts workers only for a task with missing expected raw files and stops them when that task finishes or fails. Completed tasks and tasks with all raw files present do not start workers. Grid HRRR declares `threads: 100` and caps its pool by both `snakemake@threads` and the largest initialized batch's hour count (24 by default). The grid script retains its pool across batches and stops it after extraction and joining finish.

Training GEOS declares `threads: 8` and sets Sedona query partitions from `snakemake@threads`. The training GEOS and HRRR requests total 72 threads, allowing concurrent dispatch within the launcher's 100-core budget once their inputs are ready. Grid GEOS and HRRR still each request 100 threads and therefore run separately under that budget. These thread requests do not reserve memory separately for each rule; concurrent rules share the allocation's 500 GB.

Grid HRRR also sets `OMP_NUM_THREADS`, `OPENBLAS_NUM_THREADS`, `MKL_NUM_THREADS`, and `GDAL_NUM_THREADS` to `1` before starting workers. It replaces `amadeus`'s internal `calc_check_time()` in the script's R session with a no-op to bypass expensive per-row timestamp checks; explicit UTC conversion and filtering to each batch remain in the script. This does not recover missing source files.

The GEOS, HMS, and TRI extraction scripts use `amadeusdb` and do not start mirai pools. Spatial CV preparation and Spark fitting also do not start mirai pools. Downloads still lack thread declarations matching their local pools, so Snakemake's core limit does not directly cap those download child-process counts.

Generated source data, output data, runtime state, logs, Spark warehouse files, and container images are ignored by Git. The [output README](../output/README.md) is the exception under `output/`.
