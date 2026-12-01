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

# Render using Snakevision with node and connection colors grouped by stage.
./.env/bin/python3 - <<'PY'
from pathlib import Path

import dagviz
from dagviz.render import render
from dagviz.style.metro import svg_renderer
from snakevision import SnakeVision

# Edit these colors to customize the pipeline stages.
stage_colors = {
    "initiate_": "#CC79A7",  # Purple
    "download_": "#0072B2",  # Blue
    "prepare_": "#009E73",   # Green
    "fit_": "#E69F00",       # Orange
    "predict_": "#D55E00",   # Vermilion
}
default_color = "#777777"

with Path("man/figures/pipeline_rulegraph.dot").open(encoding="utf-8") as source:
    workflow = SnakeVision(source, skip=["all"])

plot = dagviz.make_abstract_plot(workflow.dag)
palette = [default_color] * plot.colors

# Each node has a color index shared by its connections. Assign every index
# before rendering so the node and connection colors remain consistent.
for row in plot.rows:
    prefix = row.label.partition("_")[0] + "_"
    for column in row:
        if column.is_node:
            palette[column.color] = stage_colors.get(prefix, default_color)


def stage_renderer(colors, shift=0):
    style = svg_renderer()(colors, shift)
    style.colors = palette
    return style


Path("man/figures/pipeline_dag.svg").write_text(
    render(plot, stage_renderer), encoding="utf-8"
)
PY
