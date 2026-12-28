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

The current `rule all` runs through base/meta fitting, predictions and evaluation at withheld monitoring sites, the site-hours and train/test split maps, and the withheld-site evaluation plot. Training preparation merges covariates in `c90_merge.R`, separates training and test sites in `c91_split.R`, and fits imputation using only retained training data in `c92_impute.R`. Both model stages use the retained training sites; `d05_eval.R` applies the saved imputation fit to withheld predictors before evaluating the saved models. Grid preparation, prediction, and grid plots are available through explicit targets; see [pipeline rules](inst/rules/README.md#rules-and-outputs).

The legacy Spark XGBoost workflow used 10 base learners and 5 meta learners, each with a different five-fold spatial CV repeat. Its base CV, base fitting, and meta CV scripts are now archived under `inst/archive/R/`, and the workflow no longer produces their legacy artifacts. Remaining meta fitting, evaluation, and grid prediction require the saved legacy artifacts until they are migrated. The [parameter table](inst/scripts/README.md#spark-modelling) records those historical settings. Base predictions retain 16 selected covariates for the meta learners; internal OOF metrics and withheld-site metrics are saved separately.

The default endpoint also includes a nested base-fitting proof of concept through `cv_params` and `fit_base`. `cv_params` passes the configured learner count to `d03_params.R`, which currently overrides it to one learner and defines four candidates and seed `20260906`. It samples those candidates from 16 configurations using depth 2–3 and 5–10 boosting rounds, then tunes within four inner folds for each of five outer folds: 80 inner fits and five outer refits. Nested predictions and model results use separate `base/nested/` directories; they do not yet replace the existing meta-fitting or withheld-evaluation inputs. See [Spark modelling](inst/scripts/README.md#spark-modelling) for the parameter and fitting handoff.

`e00_grid.R` creates the fixed spatial grid, and `e01_grid.R` expands its sites across the initialized daily batches. Date-range changes update the temporal index without regenerating the spatial grid. Grid preparation merges covariates in `e90_merge.R` and applies the saved training imputation fit in `e92_impute.R`, processing at most 50,000 rows per chunk before base and meta prediction. Grid preparation can proceed alongside model fitting once its training-stage dependencies are available. Grid plots include maps, time series, a daily animation for June–September 2018, and an hourly animation for August 2018. The launcher limits plotting to one rule at a time and uses `--keep-going` to continue independent work after a rule fails.

The root `Snakefile` loads `config/config.yaml` and the rules in `inst/rules/`, which dispatch R scripts from `inst/scripts/` through the named `beethoven` Conda environment. Run the workflow from a repository checkout: configuration, rules, scripts, and containers are excluded from the built R package by `.Rbuildignore`.

<p align="center">
  <img src="man/figures/pipeline_dag.svg" alt="Beethoven pipeline DAG" width="600">
</p>

The committed figure shows all workflow rules through plotting, independently of the current `rule all` endpoint. It is generated by [inst/devel/snakevision.sh](inst/devel/snakevision.sh), run without target arguments. It renders dependencies without running pipeline jobs; plotting resource limits do not add edges. See [workflow graph](inst/rules/README.md#workflow-graph) for regeneration details.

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
