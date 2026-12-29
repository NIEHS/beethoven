# Workflow environment

[Back to the project README](../../README.md)

This directory records the environment used by the repository workflow. See [configuration and execution](../../config/README.md) for the launcher and Spark resource settings. Run the commands below from the repository root.

## Dependency scope

Package installation and workflow execution have different dependency scopes. [DESCRIPTION](../../DESCRIPTION) declares the R package dependencies, optional backends, and testing/documentation tools. The repository workflow additionally uses `amadeusdb`, `sedonadb`, `arrow`, `qs2`, `mirai`, `h3jsr`, `tigris`, `rsample`, `spatialsample`, and `lubridate`; TRI reduction requires `recipes` and `kernlab`. The plotting tier also uses `FNN`, `ggplot2`, `tidyr`, `ragg`, `gganimate`, `gifski`, and `png` when its targets are requested. The default endpoint includes model fitting, withheld-site evaluation, the site-hours map, and the evaluation scatter plot, so those runtime and plotting dependencies are needed for a default run. Some of these packages currently appear in `DESCRIPTION`, but installing the package's declared dependencies alone does not provision the complete workflow. Maintain the workflow environment when changing package dependency declarations. Spark fitting also requires Spark, Java, and compatible XGBoost4J-Spark JARs.

Monitoring-site imputation requires `softImpute` and runs once before the training/validation split through `beethoven::impute()`. Grid imputation applies that saved fit without refitting. `DBI` and `duckdb` support `count_sites()` and `select_best()` during base/meta tuning, as well as compressed Parquet decoding and Arrow batch streaming for grid preparation. Grid imputation writes completed chunks with `sedonadb`. Reinstall the current package checkout after changes to its exported helpers so script jobs use the intended implementations.

The annual feature merges require an `amadeusdb` build with `join_covariates(annual = ..., year_id = ...)` support. TRI extraction now also requires `amadeusdb::sedona_tri()`, introduced in 0.0.13; the scripts accept its raw outputs as files or dataset directories and use SedonaDB for reading and writing Parquet. The recorded 0.0.12 snapshot predates this interface and needs an updated `amadeusdb` installation to run the current TRI scripts. NLCD and NEI calculations continue to use `amadeus`. Training saves fitted kernel PCA recipes for grid prediction, so both domains need compatible `recipes` and `kernlab` installations.

HRRR requires GDAL's GRIB support and metadata. The grid extraction script also overrides the internal `amadeus:::` timestamp validator in its own R session; review that override when changing the installed `amadeus` version. The saved environment snapshot remains a historical record rather than a guarantee that later plotting and extraction changes are provisioned.

The optional DAG builder, `inst/devel/snakevision.sh`, uses Snakemake on `PATH`, repository-local `.env/bin/python3` with `snakevision`, `dagviz`, and `networkx`, plus `rsvg-convert` and ImageMagick's `convert`. These graph-rendering tools are separate from the R plotting dependencies and do not execute pipeline jobs.

## Pinned snapshot and restoration

The Conda rules name an existing environment rather than a YAML file for automatic creation. [beethoven.yml](beethoven.yml) pins direct dependency versions and builds from the installed `linux-64` environment as of December 2, 2026: R 4.6.1, Python 3.15.0, OpenJDK 17.0.18, GDAL 3.13.3, GEOS 3.14.1, PROJ 9.9.0, and the build tools. The GDAL plugins include NetCDF, HDF4, HDF5, and GRIB; HRRR requires GRIB support. The YAML also isolates the environment's R library through `R_LIBS`, `R_LIBS_USER`, and `R_LIBS_SITE`.

[requirements.txt](requirements.txt) was refreshed from the installed environment on December 11, 2026. It records all 158 Conda packages as exact archive URLs with MD5 hashes, plus a commented inventory of 282 R packages and three Conda-managed Python distributions. The Conda pins still match the December 2 snapshot; the R inventory includes subsequent installations and updated Git revisions. This is an installed-environment snapshot, not a list of the latest releases. To recreate the Conda packages in a separate environment from the repository root:

```bash
conda create -n beethoven-restored --file inst/conda/requirements.txt
conda env config vars set -n beethoven-restored R_LIBS="" R_LIBS_USER=NULL R_LIBS_SITE=NULL
conda activate beethoven-restored
```

Conda ignores the commented R inventory; the 268 R packages not bundled with `r-base` need separate installation. The recorded versions include `amadeus` 2.1.3 at revision `92ff43ec3ce5b8b079c7969d23e3b0fe0f06cd74`, `amadeusdb` 0.0.12 at revision `f3c450122ce83b7d089c5133132684e2c8f59a4c`, `sedonadb` 0.4.1.9000, `arrow` 25.0.1, `duckdb` 2.0.0, `mirai` 2.7.3, and `sparklyr` 1.9.6. Use each recorded Git revision, including any source subdirectory, instead of its mutable branch name. The snapshot includes development tools as well as pipeline dependencies; the external Spark installation and Snakemake launcher are outside its scope.

## Restoration limitations

In addition to the `amadeusdb` update required for TRI, the recorded snapshot has two restoration limitations: `infer` requires the absent `patchwork` package, and its installed `beethoven` 0.6.0 came from local source without a recorded Git revision. Use the checkout's `DESCRIPTION` for the current package version; the snapshot continues to describe the recorded 0.6.0 installation. The local 0.6.0 source cannot be reconstructed exactly from its metadata. The snapshot records package metadata; it does not establish installation or runtime compatibility.

The refreshed R inventory includes the animation and kernel PCA dependencies: `gganimate` 1.0.11, `gifski` 1.32.0-2, and `kernlab` 0.9-33, alongside `hms`, `progress`, `transformr`, and `tweenr`. `png`, `ragg`, and `recipes` remain listed. These commented entries still require separate R package installation; refreshing the inventory does not install packages or rebuild containers.

## Use by container builds

Container definitions and build scripts remain under `inst/container/def/` and `inst/container/sh/`. The development definition, `container_dev.def`, consumes the snapshot and rebuilds R packages with `restore_r.py`; that script adds `patchwork` 1.3.2 but requires a supported pinned source for the local `beethoven` entry before a fresh rebuild can complete. Its separate Spark installer pins Spark 4.2.0, Scala 2.13, Java 21.0.1, and XGBoost 3.4.0; these are separate from the Conda OpenJDK 17 pin. Editing the snapshot does not update an existing SIF image. The older covariates and models definitions still use their own branch-based package installations; the models definition includes CUDA support, while current Spark fitting specifies the CPU.
