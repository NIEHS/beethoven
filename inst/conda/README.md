# Workflow environment

[Back to the project README](../../README.md)

This directory records the environment used by the repository workflow. See [configuration and execution](../../config/README.md) for the launcher and Spark resource settings. Run the commands below from the repository root.

## Dependency scope

[DESCRIPTION](../../DESCRIPTION) keeps the package's mandatory dependencies in `Imports` and declares the additional R packages used by the active pipeline, optional backends, tests, and vignettes in `Suggests`. Packages already in `Imports` are not duplicated in `Suggests`. The pipeline entries include `amadeus`, `amadeusdb`, `arrow`, `DBI`, `duckdb`, `FNN`, `ggplot2`, `grDevices`, `h3jsr`, `lubridate`, `mirai`, `qs2`, `ragg`, `rsample`, `sedonadb`, `sparklyr`, `spatialsample`, `stats`, `tidyr`, and `tigris`. `grDevices` and `stats` are bundled with R. `terra` is retained for the prediction-points vignette.

Install suggested dependencies when provisioning the full workflow, for example with `remotes::install_deps(dependencies = TRUE)` from the repository root. `Remotes` retains the `amadeus` development branch and pins `amadeusdb` to the revision used by the workflow snapshot. `Additional_repositories` identifies the R-multiverse repository used for `sedonadb`; CI also configures it through [`setup-r`'s `extra-repositories` option](https://github.com/r-lib/actions/tree/v2/setup-r#inputs). Remote dependency installation follows the [`remotes` metadata conventions](https://remotes.r-lib.org/). Installing only mandatory dependencies does not provision the complete workflow. Spark fitting also requires Spark, Java, and compatible XGBoost4J-Spark JARs; the workflow uses CPU models and does not require CUDA.

## Pinned snapshot and restoration

The Conda rules name an existing environment rather than a YAML file for automatic creation. [beethoven.yml](beethoven.yml) pins direct dependency versions and builds from the installed `linux-64` environment as of December 2, 2026: R 4.6.1, Python 3.15.0, OpenJDK 17.0.18, GDAL 3.13.3, GEOS 3.14.1, PROJ 9.9.0, and the build tools. The GDAL plugins include NetCDF, HDF4, HDF5, and GRIB; HRRR requires GRIB support. The YAML also isolates the environment's R library through `R_LIBS`, `R_LIBS_USER`, and `R_LIBS_SITE`.

[requirements.txt](requirements.txt) records all 158 installed Conda packages as exact archive URLs with MD5 hashes, plus a commented inventory of 275 R packages and three Conda-managed Python distributions. This is an installed-environment snapshot, not a list of the latest releases. To recreate the Conda packages in a separate environment from the repository root:

```bash
conda create -n beethoven-restored --file inst/conda/requirements.txt
conda env config vars set -n beethoven-restored R_LIBS="" R_LIBS_USER=NULL R_LIBS_SITE=NULL
conda activate beethoven-restored
```

Conda ignores the commented R inventory; the 261 R packages not bundled with `r-base` need separate installation. The recorded versions include `amadeus` 2.1.3 at revision `282c90d92fa8ce3cd3bb59a2ea03b6846ff32c9b`, `amadeusdb` 0.0.11 at revision `59f94f143910cfc055eb99be169f479f262a9d51`, `sedonadb` 0.4.1.9000, `arrow` 25.0.1, `duckdb` 2.0.0, `mirai` 2.7.3, and `sparklyr` 1.9.6. Use each recorded Git revision, including any source subdirectory, instead of its mutable branch name. The snapshot includes development tools as well as pipeline dependencies; the external Spark installation and Snakemake launcher are outside its scope.

## Restoration limitations

Two restoration limitations remain in the installed environment: `infer` requires the absent `patchwork` package, and installed `beethoven` 0.6.0 came from local source without a recorded Git revision. The checkout's `DESCRIPTION` reports 0.6.2; the snapshot does not substitute that version for the installed package. The local 0.6.0 source cannot be reconstructed exactly from its metadata. The snapshot records package metadata; it does not establish installation or runtime compatibility.

## Use by container builds

Container definitions and build scripts remain under `inst/container/def/` and `inst/container/sh/`. The development definition, `container_dev.def`, consumes the snapshot and rebuilds R packages with `restore_r.py`; that script adds `patchwork` 1.3.2 but requires a supported pinned source for the local `beethoven` entry before a fresh rebuild can complete. Its separate Spark installer pins Spark 4.2.0, Scala 2.13, Java 21.0.1, and XGBoost 3.4.0; these are separate from the Conda OpenJDK 17 pin. Editing the snapshot does not update an existing SIF image. The older covariates and models definitions still use their own branch-based package installations; the models definition includes CUDA support, while current Spark fitting specifies the CPU.
