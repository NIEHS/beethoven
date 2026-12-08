# Configuration and execution

[Back to the project README](../README.md)

Run commands from the repository root. The [pipeline rules](../inst/rules/README.md) define dependencies, and the [workflow environment guide](../inst/conda/README.md) describes the required Conda environment and restoration steps.

## Workflow settings

Use [config.yaml](config.yaml) as the source of truth for run configuration and workload sizing.

| Setting | Current value | Use |
| --- | --- | --- |
| `chr_config_daterange` | `2018-01-01` through `2019-12-31` | Inclusive dates for downloading and processing data. |
| `chr_config_dir` | `beethoven/beethoven/input/` | Shared source-data and boundary-cache root, resolved relative to `$HOME` by the rules. GEOS extraction reads its collection subdirectories beneath this root; the CONUS boundary is cached under `conus/`. |
| `int_config_batchhours` | `240` | Consecutive UTC hours per shared time batch, with an inclusive start and exclusive end. |
| `int_config_radii` | `1000`, `5000`, `10000` | Buffer radii in meters used by training and grid GMTED, gRoads, and population calculations. HMS calculation explicitly passes `radius = 0`. |
| `int_base_iter` | `5` | Number of base learners and saved base CV repeats. |
| `int_meta_iter` | `3` | Number of meta learners and saved meta CV repeats. |
| `int_grid_res` | `8` | H3 resolution used to generate CONUS cells before development sampling. |

## SLURM launcher

[run.sh](../run.sh) enables both `--use-apptainer` and `--use-conda`. All current script rules declare the named Conda environment `beethoven`; none selects a container image.

`run.sh` requests one SLURM allocation on the `geo` partition with 20 CPUs and 250 GB of memory. Logs are written to `slurm/beethoven_<jobid>.out` and `.err`. The Snakemake core limit comes from the first script argument, then `SLURM_CPUS_PER_TASK`, then a fallback of `1`. The launcher does not request GPUs or pass `--nv`. Spark fitting connects from this allocation to the separately configured cluster, whose executor settings are independent of the launcher allocation.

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
| `XGB_NUM_ROUND` | Helper default `50`; meta script sets `100` | Boosting rounds per fold fit when no parameter grid is supplied. Base fitting uses each sampled `params$num_round` value. |
| `XGB_SEED` | `20260904` | XGBoost estimator seed; it does not control R parameter sampling or spatial CV generation. |
| `XGB_MAX_ROWS` | `0` | Optional SQL row limit; zero uses all rows. |

Both prediction scripts currently set `SPARK_CORES_MAX = 128` and `SPARK_EXECUTOR_MEMORY = "8g"`; these differ from the fitting settings above.

`spark_environment()` reads the settings into a list used explicitly by `fit_xgb_spark()`. Worker and thread overrides are applied to the estimator. Validation requires executor cores not to exceed maximum cores, threads per worker not to exceed executor cores, and workers times threads not to exceed maximum cores.

For cross-validation, model fitting, and prediction behavior, see [Spark modelling](../inst/scripts/README.md#spark-modelling).

## Local worker pools

GEOS-CF, HRRR, and HMS downloads each start 33 local mirai workers and call their respective `amadeus` download functions directly. The three pools can total 99 workers if their rules run concurrently, in addition to AQS and the parent processes. Each script sets `rate_limit = 2 / int_ndaemons`; the current `amadeus` runner multiplies this interval by the daemon count, giving each worker a nominal two-second request interval. The combined nominal rate is therefore 16.5 requests per second per pool, subject to transfer duration and throttle bursts.

GMTED starts seven local mirai workers, one per requested statistic, with the downloader's default rate limit. The other four static download scripts do not start worker pools. Each HRRR extraction script starts 100 mirai workers before its batch loop and stops them after extraction and joining have finished. The GEOS/HMS extraction scripts use `amadeusdb` and do not start mirai pools. Spatial CV preparation and Spark fitting also do not start mirai pools. The download and HRRR extraction rules declare no thread resources corresponding to those local pools, so Snakemake's core limit does not directly cap their child-process counts.

Generated source data, output data, runtime state, logs, Spark warehouse files, and container images are ignored by Git. The [output README](../output/README.md) is the exception under `output/`.
