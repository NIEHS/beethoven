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

## Workflow

`beethoven` develops an ensemble air quality modeling workflow: download source data, calculate covariates at monitoring sites and prediction locations, fit base and meta learners, generate predictions, and plot model evaluation and grid results.

Training uses QC-filtered hourly AQS observations, while prediction uses a fixed sample of 100,000 CONUS H3 cell centers. Hourly feature preparation uses 240-hour training batches and 24-hour grid batches, with the same 23 GEOS-CF and 20 HRRR variables in both domains. Annual NLCD, NEI, and TRI covariates join by site and year alongside hourly, daily, and static inputs. Grid NLCD follows the training column schema. Training GEOS, HRRR, HMS, NLCD, NEI, and TRI consume site/time schedules from AQS preparation and retain completed outputs across version directories. Training TRI applies a fixed initial kernel PCA basis to added rows; grid TRI uses the same saved recipes across its full site set.

The current `rule all` runs through nested base/meta tuning, final refits, predictions and evaluation at withheld monitoring sites, three site maps, and the withheld-site evaluation plot. Training preparation merges covariates in `c90_merge.R`, imputes the full monitoring-site predictor dataset once in `c91_impute.R`, and separates retained training and withheld validation sites in `c92_split.R`. The outcome is excluded from imputation. One of 20 spatial folds supplies approximately 5% of sites for validation; all hours at a site remain together. Validation artifacts retain their existing `test` names. Grid preparation, prediction, and grid plots are available through explicit targets; see [pipeline rules](inst/rules/README.md#rules-and-outputs).

`d01_outer.R` and `d02_inner.R` prepare five outer spatial folds and four inner folds per outer analysis set. `d03_base.R` generates its candidate grid, selects by pooled inner MAE and produces outer out-of-fold (OOF) predictions. `d04_meta.R` tunes one meta learner on those fixed OOF predictions and 16 retained covariates using the outer folds. Both fitting scripts use `count_sites()` and `select_best()` for observation counts and pooled candidate selection. The archived CV/base scripts under `inst/archive/R/` are no longer dependencies of the active model workflow.

The current search uses three base learners with eight fixed candidates each: deep, shallow, and intermediate trees. One meta learner evaluates ten candidates. Candidate assignments follow the grid's row order and are reused across folds. Inner base tuning uses `fraction = 0.25` to retain approximately 25% of each analysis set's rows while scoring every assessment row. Outer base refits, meta CV, and final refits use all eligible training rows. This requires 480 inner base fits, 15 outer base refits, 50 meta CV fits, and four final fits: 549 fits in total.

`d05_refit.R` selects final base parameters by combining saved inner-CV MAEs across outer iterations, weighted by assessment observation counts. Exact ties favor fewer rounds, shallower trees, then the lowest candidate ID. It reuses the selected meta parameters, fits each final base learner on all retained training rows and the final meta learner on their base OOF features, then predicts validation sites. `d06_eval.R` evaluates the saved validation predictions. Internal tuning scores and validation metrics are separate. See [Spark modelling](inst/scripts/README.md#spark-modelling) for current grids, sampling, and outputs.

`e00_grid.R` creates the fixed spatial grid, and `e01_grid.R` expands its sites across the initialized daily batches. Date-range changes update the temporal index without regenerating the spatial grid. Grid preparation merges covariates in `e90_merge.R` and applies the saved monitoring-site imputation fit in `e91_impute.R`, processing at most 50,000 rows per chunk. Grid prediction uses the final base and meta models under `output/model/<stage>/refit/`. Grid preparation can proceed alongside model fitting once its training-stage dependencies are available; grid prediction waits for `fit_refit`. Grid plots include maps, time series, a daily animation for June–September 2018, and an hourly animation for August 2018. The launcher limits plotting to one rule at a time and uses `--keep-going` to continue independent work after a rule fails.

The root `Snakefile` loads `config/config.yaml` and the rules in `inst/rules/`, which dispatch R scripts from `inst/scripts/` through the named `beethoven` Conda environment. Run the workflow from a repository checkout: configuration, rules, scripts, and containers are excluded from the built R package by `.Rbuildignore`.

<p align="center">
  <img src="man/figures/pipeline_dag.svg" alt="Beethoven pipeline DAG" width="600">
</p>

The DAG builder includes all workflow rules through plotting, independently of the current `rule all` endpoint. Run [inst/devel/snakevision.sh](inst/devel/snakevision.sh) without target arguments to render the current dependencies without executing pipeline jobs. Plotting resource limits do not add edges. See [workflow graph](inst/rules/README.md#workflow-graph) for details.

## Documentation

| Guide | Contents |
| --- | --- |
| [Configuration and execution](config/README.md) | Run settings, SLURM allocation, Spark resources, and local worker pools |
| [Workflow environment](inst/conda/README.md) | Dependencies, pinned environment snapshot, restoration, and limitations |
| [Pipeline rules](inst/rules/README.md) | Workflow tiers, rule names, dependencies, and declared outputs |
| [Pipeline scripts](inst/scripts/README.md) | Script catalog, source processing, AQS QC, covariates, modelling, and plots |
| [Output artifacts](output/README.md) | Artifact naming, Parquet/QS manifests, and output directory layout |

## Directory structure

```text
beethoven/
├── Snakefile              # Configuration and rule includes
├── run.sh                 # SLURM workflow launcher
├── .github/workflows/     # CI and documentation workflows
├── R/                     # Package functions
├── config/                # Runtime configuration and execution guide
├── inst/
│   ├── conda/             # Workflow environment and restoration guide
│   ├── rules/             # Snakemake rules and pipeline guide
│   └── scripts/           # R stage scripts and processing guide
├── input/                 # Downloaded source data (not tracked)
├── output/                # Generated artifacts; README.md is tracked
├── man/                   # Function documentation and figures
├── tests/                 # Unit/integration tests and fixtures
└── vignettes/             # Educational material and tutorials
```

## Contribution

To contribute developments or modifications, open a [Pull request](https://github.com/NIEHS/beethoven/pulls) into the `main` branch with a detailed description of the proposed changes. Pull requests must pass all status checks, and then will be approved or rejected by `beethoven`'s authors.

Utilize [Issues](https://github.com/NIEHS/beethoven/issues) to notify the authors of bugs, questions, or recommendations. Identify each issue with the appropriate label to help ensure a timely response.
