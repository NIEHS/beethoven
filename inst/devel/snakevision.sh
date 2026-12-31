#!/usr/bin/env bash
set -euo pipefail

# Work from the repository root.
cd "$(dirname "${BASH_SOURCE[0]}")/../.."

# Include every target rule independently of the current rule all endpoint.
# Remove Snakefile print() output and the endpoint-only aggregation rule.
dag_rules=$(snakemake --snakefile Snakefile --list-target-rules \
    | sed -n '/^all$/d; /^[[:alpha:]_][[:alnum:]_]*$/p')
mapfile -t dag_targets <<< "$dag_rules"

# Store graph source and rendered output with the package figures.
mkdir -p man/figures

# Generate the rule graph without executing pipeline jobs.
# Resource limits such as plot_slot affect scheduling, not dependency edges.
# Remove the introductory print() output from the Snakefile.
snakemake "${dag_targets[@]}" \
    --snakefile Snakefile \
    --forceall \
    --rulegraph dot \
    | sed -n '/^digraph /,$p' \
    > man/figures/pipeline_rulegraph.dot

# Render using Snakevision with node and connection colors grouped by stage.
./.env/bin/python3 - <<'PY'
from pathlib import Path
import subprocess
import xml.etree.ElementTree as ET

import dagviz
import networkx as nx
from dagviz.render import render
from dagviz.style.metro import StyleConfig, svg_renderer
from snakevision import SnakeVision

# Edit these colors to customize the pipeline stages.
stage_colors = {
    "initiate_": "#CC79A7",       # Purple
    "download_": "#0072B2",       # Blue
    "prepare_train_": "#009E73",  # Green
    "prepare_grid_": "#56B4E9",   # Sky blue
    "prepare_": "#666666",        # Gray (other preparation, including CV)
    "cv_": "#666666",             # Gray (outer/inner CV)
    "fit_": "#E69F00",            # Orange
    "predict_": "#D55E00",        # Vermilion
    "plot_": "#882255",           # Wine
}
default_color = "#777777"
# Match the longest prefix first so train/grid take precedence over prepare_.
stage_prefixes = sorted(stage_colors, key=len, reverse=True)

with Path("man/figures/pipeline_rulegraph.dot").open(encoding="utf-8") as source:
    workflow = SnakeVision(source, skip=["all"])

# Display training preparation and fitting before the grid, with plots last.
# Topological sorting still requires every dependency to precede its consumer.
# These priorities control the layout only; no dependency edges are added.
display_stages = (
    "initiate_",
    "download_",
    "prepare_train_",
    "prepare_",
    "cv_",
    "fit_",
    "prepare_grid_",
    "predict_",
    "plot_",
)
display_priority = {
    rule: rank for rank, rule in enumerate(nx.topological_sort(workflow.dag))
}
display_priority.update({"initiate_calendar": -2, "initiate_batch": -1})
display_order = list(
    nx.lexicographical_topological_sort(
        workflow.dag,
        key=lambda rule: (
            next(
                (display_stages.index(prefix) for prefix in stage_prefixes
                 if rule.startswith(prefix)),
                len(display_stages),
            ),
            display_priority[rule],
        ),
    )
)

plot = dagviz.make_abstract_plot(workflow.dag, order=display_order)
palette = [default_color] * plot.colors
# Use the full graph width so labels stay aligned as lower rows get narrower.
label_column = max(column.column for row in plot.rows for column in row) + 1

# Each node has a color index shared by its connections. Assign every index
# before rendering so the node and connection colors remain consistent.
for row in plot.rows:
    color = next(
        (stage_colors[prefix] for prefix in stage_prefixes
         if row.label.startswith(prefix)),
        default_color,
    )
    for column in row:
        if column.is_node:
            palette[column.color] = color


def stage_renderer(colors, shift=0):
    style = svg_renderer(StyleConfig(label_font_size=16))(colors, shift)
    style.colors = palette
    place_label = style.place_label

    def place_aligned_label(nodepos, at, label):
        place_label(nodepos, (label_column, at[1]), label)

    style.place_label = place_aligned_label
    return style


# Measure the rendered content so the viewBox ends just after the longest label.
# A larger preview gives subpixel bounds; the saved figure remains a vector SVG.
svg = render(plot, stage_renderer)
preview_scale = 4
preview = subprocess.run(
    ["rsvg-convert", "--zoom", str(preview_scale)],
    input=svg.encode("utf-8"), capture_output=True, check=True,
).stdout
bounds = subprocess.run(
    ["convert", "png:-", "-trim", "-format", "%w %X", "info:"],
    input=preview, capture_output=True, check=True,
).stdout.decode("utf-8").split()
content_width, content_left = map(int, bounds)
viewbox = ET.fromstring(svg).attrib["viewBox"]
left, top, width, height = map(float, viewbox.replace(",", " ").split())
width = (content_left + content_width) / preview_scale + 2
svg = svg.replace(
    f'viewBox="{viewbox}"',
    f'viewBox="{left:g} {top:g} {width:g} {height:g}"',
    1,
)
Path("man/figures/pipeline_dag.svg").write_text(svg, encoding="utf-8")
PY
