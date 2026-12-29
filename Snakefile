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
        list_inner_cv_idx="output/cv/inner/list_inner_cv_idx.qs",
        db_train_pred_base_oof_sptmpl="output/train/pred/base/nested/db_train_pred_base_oof_sptmpl.qs",
        list_base_xgb_fit="output/model/base/nested/list_base_xgb_fit.qs",
        db_train_pred_meta_oof_sptmpl="output/train/pred/meta/nested/db_train_pred_meta_oof_sptmpl.qs",
        dt_meta_xgb_eval="output/eval/meta/nested/dt_meta_xgb_eval.qs",
        list_meta_xgb_fit="output/model/meta/nested/list_meta_xgb_fit.qs",
        db_test_feat_sptmpl="output/test/feat/db_test_feat_sptmpl.qs",
        db_test_pred_base_mean_sptmpl="output/test/pred/base/mean/db_test_pred_base_mean_sptmpl.qs",
        db_test_pred_meta_mean_sptmpl="output/test/pred/meta/mean/db_test_pred_meta_mean_sptmpl.qs",
        dt_test_eval_base="output/test/eval/base/dt_test_eval_base.qs",
        dt_test_eval_meta="output/test/eval/meta/dt_test_eval_meta.qs",
        dt_test_eval_base_csv="output/test/eval/base/dt_test_eval_base.csv",
        dt_test_eval_meta_csv="output/test/eval/meta/dt_test_eval_meta.csv",
        gg_train_sites_hours_sp="output/plots/gg_train_sites_hours_sp.png",
        gg_train_sites_split_sp="output/plots/gg_train_sites_split_sp.png",
        gg_train_sites_outer_cv_sp="output/plots/gg_train_sites_outer_cv_sp.png",
        gg_test_meta_mean_observed="output/plots/gg_test_meta_mean_observed.png"

# --- Rules ----------------------------------------------------------------------------
include: "inst/rules/a01_initiate.smk"
include: "inst/rules/b01_download.smk"
include: "inst/rules/c01_calculate.smk"
include: "inst/rules/d01_model.smk"
include: "inst/rules/e01_grid.smk"
include: "inst/rules/f01_predict.smk"
include: "inst/rules/g01_plot.smk"

# --------------------------------------------------------------------------------------
