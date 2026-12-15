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
        db_train_feat_tri_sptmpl="output/train/feat/db_train_feat_tri_sptmpl.qs",
        list_train_feat_tri_pca="output/train/feat/tri/list_train_feat_tri_pca.qs"

# --- Rules ----------------------------------------------------------------------------
include: "inst/rules/a01_initiate.smk"
include: "inst/rules/b01_download.smk"
include: "inst/rules/c01_calculate.smk"
include: "inst/rules/d01_model.smk"
include: "inst/rules/e01_grid.smk"
include: "inst/rules/f01_predict.smk"
include: "inst/rules/g01_plot.smk"

# --------------------------------------------------------------------------------------
