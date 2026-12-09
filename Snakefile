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
        db_train_pred_meta_oof_sptmpl="output/train/pred/meta/oof/db_train_pred_meta_oof_sptmpl.qs",
        dt_meta_xgb_eval="output/eval/meta/dt_meta_xgb_eval.qs",
        list_meta_xgb_model="output/model/meta/list_meta_xgb_model.qs"

# --- Rules ----------------------------------------------------------------------------
include: "inst/rules/a01_initiate.smk"
include: "inst/rules/b01_download.smk"
include: "inst/rules/c01_calculate.smk"
include: "inst/rules/d01_model.smk"
include: "inst/rules/e01_grid.smk"
include: "inst/rules/f01_predict.smk"
include: "inst/rules/g01_plot.smk"

# --------------------------------------------------------------------------------------
