# --- Configuration --------------------------------------------------------------------
configfile: "config/config.yaml"

# --- Report ---------------------------------------------------------------------------
print(
    f"Running {{beethoven}} pipeline: "
    f"{config['chr_config_daterange']['start']} - "
    f"{config['chr_config_daterange']['end']}"
)

# --- Endpoint -------------------------------------------------------------------------
rule all:
    input:
        gg_train_meta_oof_observed="output/plots/gg_train_meta_oof_observed.png",
        gg_grid_meta_mean="output/plots/gg_grid_meta_mean.png",
        gg_grid_meta_members="output/plots/gg_grid_meta_members.png",
        gg_grid_meta_timeseries="output/plots/gg_grid_meta_timeseries.png",
        gg_grid_meta_daily="output/plots/gg_grid_meta_daily.gif",
        gg_grid_meta_hourly="output/plots/gg_grid_meta_hourly.gif"

# --- Rules ----------------------------------------------------------------------------
include: "inst/rules/a01_initiate.smk"
include: "inst/rules/b01_download.smk"
include: "inst/rules/c01_calculate.smk"
include: "inst/rules/d01_model.smk"
include: "inst/rules/e01_grid.smk"
include: "inst/rules/f01_predict.smk"
include: "inst/rules/g01_plot.smk"

# --------------------------------------------------------------------------------------
