# --- Outer folds ----------------------------------------------------------------------
rule cv_outer:
    input:
        chr_train_feat_yvar="output/train/feat/chr_train_feat_yvar.qs",
        chr_train_feat_dvar="output/train/feat/chr_train_feat_dvar.qs",
        chr_train_feat_xvar="output/train/feat/chr_train_feat_xvar.qs",
        db_train_feat_split_sptmpl="output/train/feat/db_train_feat_split_sptmpl.qs",
        sf_train_sites_split_sp="output/train/sites/sf_train_sites_split_sp.qs"

    output:
        list_base_params_static="output/cv/outer/list_base_params_static.qs",
        list_outer_cv_idx="output/cv/outer/list_outer_cv_idx.qs"

    conda:
        "beethoven"

    script:
        "../scripts/d01_outer.R"

# --- Inner folds ----------------------------------------------------------------------
rule cv_inner:
    input:
        list_base_params_static="output/cv/outer/list_base_params_static.qs",
        list_outer_cv_idx="output/cv/outer/list_outer_cv_idx.qs",
        sf_train_sites_split_sp="output/train/sites/sf_train_sites_split_sp.qs"

    output:
        list_inner_cv_idx="output/cv/inner/list_inner_cv_idx.qs"

    conda:
        "beethoven"

    script:
        "../scripts/d02_inner.R"

# --- Base parameters ------------------------------------------------------------------
rule cv_params:
    output:
        list_base_params_grid="output/cv/base/list_base_params_grid.qs"

    params:
        int_base_iter=config["int_base_iter"]

    conda:
        "beethoven"

    script:
        "../scripts/d03_params.R"

# --- Base learners --------------------------------------------------------------------
rule fit_base:
    input:
        db_train_feat_split_sptmpl="output/train/feat/db_train_feat_split_sptmpl.qs",
        list_base_params_static="output/cv/outer/list_base_params_static.qs",
        list_outer_cv_idx="output/cv/outer/list_outer_cv_idx.qs",
        list_inner_cv_idx="output/cv/inner/list_inner_cv_idx.qs",
        list_base_params_grid="output/cv/base/list_base_params_grid.qs"

    output:
        db_train_pred_base_oof_sptmpl="output/train/pred/base/nested/db_train_pred_base_oof_sptmpl.qs",
        list_base_xgb_fit="output/model/base/nested/list_base_xgb_fit.qs"

    conda:
        "beethoven"

    script:
        "../scripts/d04_base.R"

# --- Meta learners --------------------------------------------------------------------
rule fit_meta:
    input:
        list_base_params_static="output/cv/outer/list_base_params_static.qs",
        db_train_pred_base_oof_sptmpl="output/train/pred/base/nested/db_train_pred_base_oof_sptmpl.qs",
        list_outer_cv_idx="output/cv/outer/list_outer_cv_idx.qs"

    output:
        db_train_pred_meta_oof_sptmpl="output/train/pred/meta/nested/db_train_pred_meta_oof_sptmpl.qs",
        dt_meta_xgb_eval="output/eval/meta/nested/dt_meta_xgb_eval.qs",
        list_meta_xgb_fit="output/model/meta/nested/list_meta_xgb_fit.qs"

    conda:
        "beethoven"

    script:
        "../scripts/d05_meta.R"

# --- Final refits and validation predictions -------------------------------------------
rule fit_refit:
    input:
        db_train_feat_split_sptmpl="output/train/feat/db_train_feat_split_sptmpl.qs",
        db_test_feat_split_sptmpl="output/test/feat/db_test_feat_split_sptmpl.qs",
        db_train_pred_base_oof_sptmpl="output/train/pred/base/nested/db_train_pred_base_oof_sptmpl.qs",
        sf_train_sites_split_sp="output/train/sites/sf_train_sites_split_sp.qs",
        sf_test_sites_split_sp="output/test/sites/sf_test_sites_split_sp.qs",
        list_base_params_static="output/cv/outer/list_base_params_static.qs",
        list_base_xgb_fit="output/model/base/nested/list_base_xgb_fit.qs",
        list_meta_xgb_fit="output/model/meta/nested/list_meta_xgb_fit.qs"

    output:
        list_base_xgb_model="output/model/base/refit/list_base_xgb_model.qs",
        list_meta_xgb_model="output/model/meta/refit/list_meta_xgb_model.qs",
        db_test_pred_base_mean_sptmpl="output/test/pred/base/mean/db_test_pred_base_mean_sptmpl.qs",
        db_test_pred_meta_mean_sptmpl="output/test/pred/meta/mean/db_test_pred_meta_mean_sptmpl.qs"

    conda:
        "beethoven"

    script:
        "../scripts/d06_refit.R"

# --- Evaluate -------------------------------------------------------------------------
rule fit_evaluation:
    input:
        db_test_feat_split_sptmpl="output/test/feat/db_test_feat_split_sptmpl.qs",
        sf_test_sites_split_sp="output/test/sites/sf_test_sites_split_sp.qs",
        chr_train_feat_yvar="output/train/feat/chr_train_feat_yvar.qs",
        chr_train_feat_dvar="output/train/feat/chr_train_feat_dvar.qs",
        list_base_xgb_model="output/model/base/refit/list_base_xgb_model.qs",
        list_meta_xgb_model="output/model/meta/refit/list_meta_xgb_model.qs",
        db_test_pred_base_mean_sptmpl="output/test/pred/base/mean/db_test_pred_base_mean_sptmpl.qs",
        db_test_pred_meta_mean_sptmpl="output/test/pred/meta/mean/db_test_pred_meta_mean_sptmpl.qs",

    output:
        dt_test_eval_base="output/test/eval/base/dt_test_eval_base.qs",
        dt_test_eval_meta="output/test/eval/meta/dt_test_eval_meta.qs",
        dt_test_eval_base_csv="output/test/eval/base/dt_test_eval_base.csv",
        dt_test_eval_meta_csv="output/test/eval/meta/dt_test_eval_meta.csv"

    conda:
        "beethoven"

    script:
        "../scripts/d07_eval.R"

# --------------------------------------------------------------------------------------
