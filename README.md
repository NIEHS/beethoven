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

Training uses QC-filtered hourly AQS observations, while prediction uses H3 cell centers. Spark XGBoost base and meta learners produce out-of-fold training predictions and grid predictions. The plotting tier evaluates the meta learners and produces maps and time series.

The root `Snakefile` loads `config/config.yaml` and the rules in `inst/rules/`, which dispatch R scripts from `inst/scripts/` through the named `beethoven` Conda environment. Run the workflow from a repository checkout: configuration, rules, scripts, and containers are excluded from the built R package by `.Rbuildignore`.

<p align="center">
  <img src="man/figures/pipeline_dag.svg" alt="Beethoven pipeline DAG" width="500">
</p>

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
