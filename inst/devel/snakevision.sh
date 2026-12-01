#!/usr/bin/env bash
set -euo pipefail

# Work from the repository root.
cd "$(dirname "${BASH_SOURCE[0]}")/../.."

# Optional first argument selects a different endpoint.
dag_target="${1:-predict_grid_meta}"

# Store graph source and rendered output with the package figures.
mkdir -p man/figures

# Generate the rule graph without executing pipeline jobs.
# Remove the introductory print() output from the Snakefile.
snakemake "${dag_target}" \
    --snakefile Snakefile \
    --forceall \
    --rulegraph dot \
    | sed -n '/^digraph /,$p' \
    > man/figures/pipeline_rulegraph.dot

# Render using the Snakevision installation already in this repository.
./.env/bin/snakevision \
    --skip-rules all \
    --output man/figures/pipeline_dag.svg \
    man/figures/pipeline_rulegraph.dot
