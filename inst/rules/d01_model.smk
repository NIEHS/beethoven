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

# --- Base learners --------------------------------------------------------------------
rule prepare_base_cv:
    input:
        chr_train_feat_yvar="output/train/feat/chr_train_feat_yvar.qs",
        chr_train_feat_dvar="output/train/feat/chr_train_feat_dvar.qs",
        chr_train_feat_xvar="output/train/feat/chr_train_feat_xvar.qs",
        db_train_feat_split_sptmpl="output/train/feat/db_train_feat_split_sptmpl.qs",
        sf_train_sites_split_sp="output/train/sites/sf_train_sites_split_sp.qs"

    output:
        list_base_params_static="output/cv/base/list_base_params_static.qs",
        list_base_cv_idx="output/cv/base/list_base_cv_idx.qs"
    
    params:
        int_base_iter=config["int_base_iter"]

    conda:
        "beethoven"

    script:
        "../scripts/d01_cvbase.R"

rule fit_base:
    input:
        db_train_feat_split_sptmpl="output/train/feat/db_train_feat_split_sptmpl.qs",
        list_base_params_static="output/cv/base/list_base_params_static.qs",
        list_base_cv_idx="output/cv/base/list_base_cv_idx.qs"

    output:
        db_train_pred_base_oof_sptmpl="output/train/pred/base/oof/db_train_pred_base_oof_sptmpl.qs",
        dt_base_xgb_eval="output/eval/base/dt_base_xgb_eval.qs",
        list_base_xgb_model="output/model/base/list_base_xgb_model.qs"

    conda:
        "beethoven"

    script:
        "../scripts/d02_base.R"

# --- Meta learners --------------------------------------------------------------------
rule prepare_meta_cv:
    input:
        list_base_params_static="output/cv/base/list_base_params_static.qs",
        sf_train_sites_split_sp="output/train/sites/sf_train_sites_split_sp.qs"

    output:
        list_meta_cv_idx="output/cv/meta/list_meta_cv_idx.qs"
    
    params:
        int_meta_iter=config["int_meta_iter"]

    conda:
        "beethoven"

    script:
        "../scripts/d03_cvmeta.R"

rule fit_meta:
    input:
        list_base_params_static="output/cv/base/list_base_params_static.qs",
        db_train_pred_base_oof_sptmpl="output/train/pred/base/oof/db_train_pred_base_oof_sptmpl.qs",
        list_meta_cv_idx="output/cv/meta/list_meta_cv_idx.qs"

    output:
        db_train_pred_meta_oof_sptmpl="output/train/pred/meta/oof/db_train_pred_meta_oof_sptmpl.qs",
        dt_meta_xgb_eval="output/eval/meta/dt_meta_xgb_eval.qs",
        list_meta_xgb_model="output/model/meta/list_meta_xgb_model.qs"

    conda:
        "beethoven"

    script:
        "../scripts/d04_meta.R"

# --- Evaluate -------------------------------------------------------------------------
rule fit_evaluation:
    input:
        db_test_feat_split_sptmpl="output/test/feat/db_test_feat_split_sptmpl.qs",
        sf_test_sites_split_sp="output/test/sites/sf_test_sites_split_sp.qs",
        chr_train_feat_yvar="output/train/feat/chr_train_feat_yvar.qs",
        chr_train_feat_dvar="output/train/feat/chr_train_feat_dvar.qs",
        chr_train_feat_xvar="output/train/feat/chr_train_feat_xvar.qs",
        list_base_xgb_model="output/model/base/list_base_xgb_model.qs",
        list_meta_xgb_model="output/model/meta/list_meta_xgb_model.qs"

    output:
        db_test_feat_sptmpl="output/test/feat/db_test_feat_sptmpl.qs",
        db_test_pred_base_mean_sptmpl="output/test/pred/base/mean/db_test_pred_base_mean_sptmpl.qs",
        db_test_pred_meta_mean_sptmpl="output/test/pred/meta/mean/db_test_pred_meta_mean_sptmpl.qs",
        dt_test_eval_base="output/test/eval/base/dt_test_eval_base.qs",
        dt_test_eval_meta="output/test/eval/meta/dt_test_eval_meta.qs",
        dt_test_eval_base_csv="output/test/eval/base/dt_test_eval_base.csv",
        dt_test_eval_meta_csv="output/test/eval/meta/dt_test_eval_meta.csv"

    conda:
        "beethoven"

    script:
        "../scripts/d05_eval.R"

# --------------------------------------------------------------------------------------
