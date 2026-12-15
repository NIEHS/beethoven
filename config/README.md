# Configuration and execution

[Back to the project README](../README.md)

Run commands from the repository root. The [pipeline rules](../inst/rules/README.md) define dependencies, and the [workflow environment guide](../inst/conda/README.md) describes the required Conda environment and restoration steps.

## Workflow settings

Use [config.yaml](config.yaml) as the source of truth for run configuration and workload sizing.

| Setting | Current value | Use |
| --- | --- | --- |
| `chr_config_daterange` | `2018-01-01` through `2019-12-31` | Inclusive dates for downloading and processing data. |
| `chr_config_dir` | `beethoven/beethoven/input/` | Shared source-data and boundary-cache root, resolved relative to `$HOME` by the rules. GEOS extraction reads its collection subdirectories beneath this root; the CONUS boundary is cached under `conus/`. |
| `int_config_batch240` | `240` | Consecutive UTC hours per AQS/training feature batch (10 days). |
| `int_config_batch24` | `24` | Consecutive UTC hours per grid index, extraction, and merge batch (one day). |
| `int_config_radii` | `1000`, `5000`, `10000` | Buffer radii in meters for NLCD, GMTED, gRoads, and population; exponential decay ranges for TRI. NEI uses county totals without a radius, and HMS explicitly passes `radius = 0`. |
| `int_base_iter` | `10` | Number of base CV repeats and fitted learners, with one parameter row per repeat. |
| `int_meta_iter` | `5` | Number of meta CV repeats and fitted learners, with one parameter row per repeat. |
| `int_grid_res` | `8` | H3 resolution used to generate CONUS cells before development sampling. |

Both batch sizes use an inclusive start and exclusive end in UTC, with a shorter final batch if needed. The current date range produces 73 training batches and 730 grid batches. Separate `*_feat_*` and `*_grid_*` initialization objects preserve the common study period while allowing different batch sizes. Changing a batch size requires regenerating the affected domain's temporal caches and manifests.

Annual NLCD, NEI, and TRI extraction is separate from hourly batching. Both TRI scripts pass all sites and configured years to `amadeusdb::sedona_tri()`, with `batch = 1L` specifying reporting years per raw output dataset. The scripts collect the raw values across all sites and years for PCA fitting or application; they do not split sites into separate PCA batches. TRI passes `int_config_radii` as `decay_range`, with the default threshold considering facilities within five times each range (5, 25, and 50 km), and `radius = 0L` leaves the locations unbuffered. See [annual sources](../inst/scripts/README.md#annual-sources) for inventory mapping and PCA behavior.

`d02_base.R` and `d04_meta.R` construct parameter tables with one row per saved CV repeat. Each stage repeats a single hyperparameter setting across its distinct CV repeats, giving 10 base and 5 meta learners. Settings and the base passthrough set are described under [Spark modelling](../inst/scripts/README.md#spark-modelling). Animation date windows and rendering settings are set directly in `g04_daily.R` and `g05_hourly.R`.

## SLURM launcher

[run.sh](../run.sh) enables both `--use-apptainer` and `--use-conda`. All current script rules declare the named Conda environment `beethoven`; none selects a container image.

The current default target is `output/train/feat/db_train_feat_sptmpl.qs`, the merged training feature manifest. Downstream stages require explicit targets such as `fit_meta`, `prepare_grid_feat`, `predict_grid_meta`, or the [plotting rules](../inst/rules/README.md#rules-and-outputs).

`run.sh` requests one SLURM allocation on the `geo` partition with 100 CPUs and 500 GB of memory. Logs are written to `slurm/beethoven_<jobid>.out` and `.err`. The Snakemake core limit comes from the first script argument, then `SLURM_CPUS_PER_TASK`, then a fallback of `1`. The launcher does not request GPUs or pass `--nv`. Spark fitting connects from this allocation to the separately configured cluster, whose executor settings are independent of the launcher allocation.

The launcher passes Snakemake's `--keep-going`: independent eligible rules can continue after a failure, while rules requiring the failed output remain blocked. To inspect the planned work with the same workflow options without running jobs:

```bash
snakemake --dry-run --cores 100 --keep-going --resources plot_slot=1 \
    --use-conda --use-apptainer -p
```

Snakemake tracks declared manifests, not the Parquet paths stored inside them. Extending the date range can also introduce new AQS sites that are absent from existing caches; automatic backfill for those sites is not implemented. Review [tracking and referenced data](../output/README.md#tracking-and-referenced-data) when extending the study, rebuilding pruned caches, or changing the covariate selection.

All five plotting rules declare `resources: plot_slot=1`, and `run.sh` supplies `--resources plot_slot=1`. This permits one plotting job at a time without imposing an order or blocking unrelated rules. It does not allocate memory or limit a plot's CPU threads. Direct Snakemake invocations need the same resource flag to enforce this limit.

## Spark runtime settings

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
| `XGB_NUM_ROUND` | Helper default `50`; meta script sets `100` | Fallback when no parameter grid is supplied. Both fitting scripts override it with each row's `params$num_round`. |
| `XGB_SEED` | `20260904` | XGBoost estimator seed; it does not seed spatial CV generation. |
| `XGB_MAX_ROWS` | `0` | Optional SQL row limit; zero uses all rows. |

Both prediction scripts currently set `SPARK_CORES_MAX = 256` and `SPARK_EXECUTOR_MEMORY = "8g"`; these differ from the fitting settings above. Base prediction can overlap with meta fitting once grid features and base models are ready, so the shared Spark cluster must accommodate both applications or their requested resources must be reduced.

`spark_environment()` reads the settings into a list used explicitly by `fit_xgb_spark()`. Worker and thread overrides are applied to the estimator. Validation requires executor cores not to exceed maximum cores, threads per worker not to exceed executor cores, and workers times threads not to exceed maximum cores.

For cross-validation, model fitting, and prediction behavior, see [Spark modelling](../inst/scripts/README.md#spark-modelling).

## Local worker pools

GEOS-CF, HRRR, and HMS downloads each start 33 local mirai workers and call their respective `amadeus` download functions directly. The three pools can total 99 workers if their rules run concurrently, in addition to AQS and the parent processes. Each script sets `rate_limit = 2 / int_ndaemons`; the current `amadeus` runner multiplies this interval by the daemon count, giving each worker a nominal two-second request interval. The combined nominal rate is therefore 16.5 requests per second per pool, subject to transfer duration and throttle bursts.

GMTED starts seven local mirai workers, one per requested statistic, with the downloader's default rate limit. The other four static download scripts do not start worker pools. Training HRRR extraction starts 100 mirai workers only for a task with missing expected raw files and stops them when that task finishes or fails. Completed tasks and tasks with all raw files present do not start workers. Grid HRRR declares `threads: 24` and starts the number of workers supplied through `snakemake@threads`, allowing Snakemake to scale it down. The grid script retains its pool across batches and stops it after extraction and joining finish.

Grid HRRR also sets `OMP_NUM_THREADS`, `OPENBLAS_NUM_THREADS`, `MKL_NUM_THREADS`, and `GDAL_NUM_THREADS` to `1` before starting workers. It replaces `amadeus`'s internal `calc_check_time()` in the script's R session with a no-op to bypass expensive per-row timestamp checks; explicit UTC conversion and filtering to each batch remain in the script. This does not recover missing source files.

The GEOS, HMS, and TRI extraction scripts use `amadeusdb` and do not start mirai pools. Spatial CV preparation and Spark fitting also do not start mirai pools. Downloads and training HRRR still lack thread declarations matching their local pools, so Snakemake's core limit does not directly cap those child-process counts.

Generated source data, output data, runtime state, logs, Spark warehouse files, and container images are ignored by Git. The [output README](../output/README.md) is the exception under `output/`.
