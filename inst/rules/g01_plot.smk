# --- Evaluation -----------------------------------------------------------------------
rule plot_evaluation:
    input:
        list_meta_xgb_model=ancient("output/model/meta/list_meta_xgb_model.qs"),
        db_train_pred_meta_oof_sptmpl="output/train/pred/meta/oof/db_train_pred_meta_oof_sptmpl.qs"

    output:
        gg_train_meta_oof_observed="output/plots/gg_train_meta_oof_observed.png"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"])

    conda:
        "beethoven"

    script:
        "../scripts/g01_eval.R"

# --- Maps -----------------------------------------------------------------------------
rule plot_maps:
    input:
        sf_grid_sites_sp="output/grid/sites/sf_grid_sites_sp.qs",
        db_grid_pred_meta_mean_sptmpl="output/grid/pred/meta/mean/db_grid_pred_meta_mean_sptmpl.qs"

    output:
        gg_grid_meta_mean="output/plots/gg_grid_meta_mean.png",
        gg_grid_meta_members="output/plots/gg_grid_meta_members.png",

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"])

    conda:
        "beethoven"

    script:
        "../scripts/g02_map.R"

# --- Time series --------------------------------------------------------------------==
rule plot_timeseries:
    input:
        db_grid_pred_meta_mean_sptmpl="output/grid/pred/meta/mean/db_grid_pred_meta_mean_sptmpl.qs"

    output:
        gg_grid_meta_timeseries="output/plots/gg_grid_meta_timeseries.png",

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"])

    conda:
        "beethoven"

    script:
        "../scripts/g03_time.R"

# --- Animation ------------------------------------------------------------------------
# rule plot_animation:
#     input:
#         sf_grid_sites_sp="output/grid/sites/sf_grid_sites_sp.qs",
#         db_grid_pred_meta_mean_sptmpl="output/grid/pred/meta/mean/db_grid_pred_meta_mean_sptmpl.qs"

#     output:
#         gg_grid_meta_daily="output/plots/gg_grid_meta_daily.gif"

#     params:
#         chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"])

#     conda:
#         "beethoven"

#     script:
#         "../scripts/g04_animation.R"

# --------------------------------------------------------------------------------------
