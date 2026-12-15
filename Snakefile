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
        sf_train_sites_sp="output/train/sites/sf_train_sites_sp.qs",
        db_train_obs_aqs_sptmpl="output/train/feat/db_train_obs_aqs_sptmpl.qs",
        list_train_feat_schedule_daily_tmpl="output/train/schedule/list_train_feat_schedule_daily_tmpl.qs",
        list_train_feat_schedule_annual_tmpl="output/train/schedule/list_train_feat_schedule_annual_tmpl.qs"

# --- Rules ----------------------------------------------------------------------------
include: "inst/rules/a01_initiate.smk"
include: "inst/rules/b01_download.smk"
include: "inst/rules/c01_calculate.smk"
include: "inst/rules/d01_model.smk"
include: "inst/rules/e01_grid.smk"
include: "inst/rules/f01_predict.smk"
include: "inst/rules/g01_plot.smk"

# --------------------------------------------------------------------------------------
