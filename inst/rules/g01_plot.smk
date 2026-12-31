# --- Monitoring sites -----------------------------------------------------------------
rule plot_sites:
    input:
        sf_train_sites_sp="output/train/sites/sf_train_sites_sp.qs",
        sf_train_sites_split_sp="output/train/sites/sf_train_sites_split_sp.qs",
        sf_test_sites_split_sp="output/test/sites/sf_test_sites_split_sp.qs",
        list_outer_cv_idx="output/cv/outer/list_outer_cv_idx.qs",
        db_train_feat_merge_sptmpl="output/train/feat/db_train_feat_merge_sptmpl.qs"

    output:
        gg_train_sites_hours_sp="output/plots/gg_train_sites_hours_sp.png",
        gg_train_sites_split_sp="output/plots/gg_train_sites_split_sp.png",
        gg_train_sites_outer_cv_sp="output/plots/gg_train_sites_outer_cv_sp.png"

    resources:
        plot_slot=1

    conda:
        "beethoven"

    script:
        "../scripts/g01_sites.R"

# --- Evaluation -----------------------------------------------------------------------
rule plot_evaluation:
    input:
        list_meta_xgb_model="output/model/meta/refit/list_meta_xgb_model.qs",
        db_test_feat_split_sptmpl="output/test/feat/db_test_feat_split_sptmpl.qs",
        db_test_pred_meta_mean_sptmpl="output/test/pred/meta/mean/db_test_pred_meta_mean_sptmpl.qs",
        dt_test_eval_meta="output/test/eval/meta/dt_test_eval_meta.qs"

    output:
        gg_test_meta_mean_observed="output/plots/gg_test_meta_mean_observed.png"

    resources:
        plot_slot=1

    conda:
        "beethoven"

    script:
        "../scripts/g02_eval.R"

# --- Maps -----------------------------------------------------------------------------
rule plot_maps:
    input:
        sf_grid_sites_sp="output/grid/sites/sf_grid_sites_sp.qs",
        db_grid_pred_meta_mean_sptmpl="output/grid/pred/meta/mean/db_grid_pred_meta_mean_sptmpl.qs"

    output:
        gg_grid_meta_mean="output/plots/gg_grid_meta_mean.png",
        gg_grid_meta_members="output/plots/gg_grid_meta_members.png",

    resources:
        plot_slot=1

    conda:
        "beethoven"

    script:
        "../scripts/g03_map.R"

# --- Time series --------------------------------------------------------------------==
rule plot_timeseries:
    input:
        db_grid_pred_meta_mean_sptmpl="output/grid/pred/meta/mean/db_grid_pred_meta_mean_sptmpl.qs"

    output:
        gg_grid_meta_timeseries="output/plots/gg_grid_meta_timeseries.png",

    resources:
        plot_slot=1

    conda:
        "beethoven"

    script:
        "../scripts/g04_time.R"

# --- Daily animation ------------------------------------------------------------------
rule plot_daliy_animation:
    input:
        sf_grid_sites_sp="output/grid/sites/sf_grid_sites_sp.qs",
        db_grid_pred_meta_mean_sptmpl="output/grid/pred/meta/mean/db_grid_pred_meta_mean_sptmpl.qs"

    output:
        gg_grid_meta_daily="output/plots/gg_grid_meta_daily.gif"

    resources:
        plot_slot=1

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"])

    conda:
        "beethoven"

    script:
        "../scripts/g05_daily.R"

# --- Hourly animation -----------------------------------------------------------------
rule plot_hourly_animation:
    input:
        sf_grid_sites_sp="output/grid/sites/sf_grid_sites_sp.qs",
        db_grid_pred_meta_mean_sptmpl="output/grid/pred/meta/mean/db_grid_pred_meta_mean_sptmpl.qs"

    output:
        gg_grid_meta_hourly="output/plots/gg_grid_meta_hourly.gif"

    resources:
        plot_slot=1

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"])

    conda:
        "beethoven"

    script:
        "../scripts/g06_hourly.R"

# --------------------------------------------------------------------------------------
