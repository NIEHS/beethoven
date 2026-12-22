# --- Hourly ---------------------------------------------------------------------------
# --- AQS ------------------------------------------------------------------------------
rule prepare_train_obs_aqs:
    input:
        chr_init_dates="output/init/chr_init_dates.qs",
        int_init_years="output/init/int_init_years.qs",
        list_feat_index_tmpl="output/init/list_feat_index_tmpl.qs",
        list_feat_stamp_tmpl="output/init/list_feat_stamp_tmpl.qs",
        chr_feat_stamp_tmpl="output/init/chr_feat_stamp_tmpl.qs",
        list_dl_aqs="output/download/list_dl_aqs.qs",
        list_dl_geos=ancient("output/download/list_dl_geos.qs"),
        list_dl_hrrr=ancient("output/download/list_dl_hrrr.qs"),
        list_dl_hms=ancient("output/download/list_dl_hms.qs"),
        list_dl_nlcd=ancient("output/download/list_dl_nlcd.qs"),
        list_dl_nei=ancient("output/download/list_dl_nei.qs"),
        list_dl_tri=ancient("output/download/list_dl_tri.qs"),
        list_dl_gmted=ancient("output/download/list_dl_gmted.qs"),
        list_dl_koppengeiger=ancient("output/download/list_dl_koppengeiger.qs"),
        list_dl_ecoregions=ancient("output/download/list_dl_ecoregions.qs"),
        list_dl_groads=ancient("output/download/list_dl_groads.qs"),
        list_dl_population=ancient("output/download/list_dl_population.qs"),

    output:
        sf_train_sites_sp="output/train/sites/sf_train_sites_sp.qs",
        db_train_obs_aqs_sptmpl="output/train/feat/db_train_obs_aqs_sptmpl.qs",
        list_train_feat_schedule_daily_tmpl="output/train/schedule/list_train_feat_schedule_daily_tmpl.qs",
        list_train_feat_schedule_annual_tmpl="output/train/schedule/list_train_feat_schedule_annual_tmpl.qs"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"]),
        chr_train_feat_schedule_state_tmpl="output/train/schedule/list_train_feat_schedule_state_tmpl.qs"

    conda:
        "beethoven"

    script:
        "../scripts/c01_aqs.R"

# --- GEOS -----------------------------------------------------------------------------
rule prepare_train_feat_geos:
    input:
        list_train_feat_schedule_daily_tmpl="output/train/schedule/list_train_feat_schedule_daily_tmpl.qs",
        chr_feat_stamp_tmpl="output/init/chr_feat_stamp_tmpl.qs",
        list_dl_geos="output/download/list_dl_geos.qs"

    output:
        db_train_feat_geos_sptmpl="output/train/feat/db_train_feat_geos_sptmpl.qs",
        list_iter_geos="output/train/feat/list_iter_geos.qs"

    threads: 8

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"])

    conda:
        "beethoven"

    script:
        "../scripts/c02_geos.R"

# --- HRRR -----------------------------------------------------------------------------
rule prepare_train_feat_hrrr:
    input:
        list_train_feat_schedule_daily_tmpl="output/train/schedule/list_train_feat_schedule_daily_tmpl.qs",
        chr_feat_stamp_tmpl="output/init/chr_feat_stamp_tmpl.qs",
        list_dl_hrrr="output/download/list_dl_hrrr.qs"

    output:
        db_train_feat_hrrr_sptmpl="output/train/feat/db_train_feat_hrrr_sptmpl.qs",
        list_iter_hrrr="output/train/feat/list_iter_hrrr.qs"

    threads: 64

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"])

    conda:
        "beethoven"

    script:
        "../scripts/c03_hrrr.R"

# --- Daily ----------------------------------------------------------------------------
# --- HMS ------------------------------------------------------------------------------
rule prepare_train_feat_hms:
    input:
        list_train_feat_schedule_daily_tmpl="output/train/schedule/list_train_feat_schedule_daily_tmpl.qs",
        chr_feat_stamp_tmpl="output/init/chr_feat_stamp_tmpl.qs",
        list_dl_hms="output/download/list_dl_hms.qs"

    output:
        db_train_feat_hms_sptmpl="output/train/feat/db_train_feat_hms_sptmpl.qs"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"])

    conda:
        "beethoven"

    script:
        "../scripts/c10_hms.R"

# --- Annual ---------------------------------------------------------------------------
# --- NLCD -----------------------------------------------------------------------------
rule prepare_train_feat_nlcd:
    input:
        list_train_feat_schedule_annual_tmpl="output/train/schedule/list_train_feat_schedule_annual_tmpl.qs",
        list_dl_nlcd="output/download/list_dl_nlcd.qs"

    output:
        db_train_feat_nlcd_sptmpl="output/train/feat/db_train_feat_nlcd_sptmpl.qs"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"]),
        int_config_radii=config["int_config_radii"]

    conda:
        "beethoven"

    script:
        "../scripts/c20_nlcd.R"

# --- NEI ------------------------------------------------------------------------------
rule prepare_train_feat_nei:
    input:
        list_train_feat_schedule_annual_tmpl="output/train/schedule/list_train_feat_schedule_annual_tmpl.qs",
        list_dl_nei="output/download/list_dl_nei.qs"

    output:
        db_train_feat_nei_sptmpl="output/train/feat/db_train_feat_nei_sptmpl.qs"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"]),
        int_config_radii=config["int_config_radii"]

    conda:
        "beethoven"

    script:
        "../scripts/c21_nei.R"

# --- TRI ------------------------------------------------------------------------------
rule prepare_train_feat_tri:
    input:
        list_train_feat_schedule_annual_tmpl="output/train/schedule/list_train_feat_schedule_annual_tmpl.qs",
        list_dl_tri="output/download/list_dl_tri.qs"

    output:
        db_train_feat_tri_sptmpl="output/train/feat/db_train_feat_tri_sptmpl.qs",
        list_train_feat_tri_pca="output/train/feat/tri/list_train_feat_tri_pca.qs"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"]),
        int_config_radii=config["int_config_radii"]

    conda:
        "beethoven"

    script:
        "../scripts/c22_tri.R"
# --------------------------------------------------------------------------------------

# --- Static ---------------------------------------------------------------------------
# --- GMTED ----------------------------------------------------------------------------
rule prepare_train_feat_gmted:
    input:
        sf_train_sites_sp="output/train/sites/sf_train_sites_sp.qs",
        list_dl_gmted="output/download/list_dl_gmted.qs"

    output:
        db_train_feat_gmted_sp="output/train/feat/db_train_feat_gmted_sp.qs",
        list_iter_gmted="output/train/feat/list_iter_gmted.qs"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"]),
        int_config_radii=config["int_config_radii"]

    conda:
        "beethoven"

    script:
        "../scripts/c30_gmted.R"

# --- Koppen-Geiger --------------------------------------------------------------------
rule prepare_train_feat_koppengeiger:
    input:
        sf_train_sites_sp="output/train/sites/sf_train_sites_sp.qs",
        list_dl_koppengeiger="output/download/list_dl_koppengeiger.qs"

    output:
        db_train_feat_koppengeiger_sp="output/train/feat/db_train_feat_koppengeiger_sp.parquet"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"])

    conda:
        "beethoven"

    script:
        "../scripts/c31_koppengeiger.R"

# --- Ecoregions -----------------------------------------------------------------------
rule prepare_train_feat_ecoregions:
    input:
        sf_train_sites_sp="output/train/sites/sf_train_sites_sp.qs",
        list_dl_ecoregions="output/download/list_dl_ecoregions.qs"

    output:
        db_train_feat_ecoregions_sp="output/train/feat/db_train_feat_ecoregions_sp.parquet"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"])

    conda:
        "beethoven"

    script:
        "../scripts/c32_ecoregions.R"

# --- gROADS ---------------------------------------------------------------------------
rule prepare_train_feat_groads:
    input:
        sf_train_sites_sp="output/train/sites/sf_train_sites_sp.qs",
        list_dl_groads="output/download/list_dl_groads.qs"

    output:
        db_train_feat_groads_sp="output/train/feat/db_train_feat_groads_sp.parquet"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"]),
        int_config_radii=config["int_config_radii"]

    conda:
        "beethoven"

    script:
        "../scripts/c33_groads.R"

# --- Population -----------------------------------------------------------------------
rule prepare_train_feat_population:
    input:
        sf_train_sites_sp="output/train/sites/sf_train_sites_sp.qs",
        list_dl_population="output/download/list_dl_population.qs"

    output:
        db_train_feat_population_sp="output/train/feat/db_train_feat_population_sp.parquet"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"]),
        int_config_radii=config["int_config_radii"]

    conda:
        "beethoven"

    script:
        "../scripts/c34_population.R"

# --- Derived --------------------------------------------------------------------------
# --- Spacetime ------------------------------------------------------------------------
rule prepare_train_feat_spacetime:
    input:
        chr_init_dates="output/init/chr_init_dates.qs",
        list_feat_index_tmpl="output/init/list_feat_index_tmpl.qs",
        chr_feat_stamp_tmpl="output/init/chr_feat_stamp_tmpl.qs",
        sf_train_sites_sp="output/train/sites/sf_train_sites_sp.qs"

    output:
        db_train_feat_spacetime_sptmpl="output/train/feat/db_train_feat_spacetime_sptmpl.qs"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"])

    conda:
        "beethoven"

    script:
        "../scripts/c40_spacetime.R"

# --- Merge ----------------------------------------------------------------------------
rule prepare_train_feat_merge:
    input:
        chr_init_dates="output/init/chr_init_dates.qs",
        sf_train_sites_sp="output/train/sites/sf_train_sites_sp.qs",
        chr_feat_stamp_tmpl="output/init/chr_feat_stamp_tmpl.qs",
        db_train_obs_aqs_sptmpl="output/train/feat/db_train_obs_aqs_sptmpl.qs",
        db_train_feat_geos_sptmpl="output/train/feat/db_train_feat_geos_sptmpl.qs",
        db_train_feat_hrrr_sptmpl="output/train/feat/db_train_feat_hrrr_sptmpl.qs",
        db_train_feat_hms_sptmpl="output/train/feat/db_train_feat_hms_sptmpl.qs",
        db_train_feat_spacetime_sptmpl="output/train/feat/db_train_feat_spacetime_sptmpl.qs",
        db_train_feat_nlcd_sptmpl="output/train/feat/db_train_feat_nlcd_sptmpl.qs",
        db_train_feat_nei_sptmpl="output/train/feat/db_train_feat_nei_sptmpl.qs",
        db_train_feat_tri_sptmpl="output/train/feat/db_train_feat_tri_sptmpl.qs",
        db_train_feat_gmted_sp="output/train/feat/db_train_feat_gmted_sp.qs",
        db_train_feat_koppengeiger_sp="output/train/feat/db_train_feat_koppengeiger_sp.parquet",
        db_train_feat_ecoregions_sp="output/train/feat/db_train_feat_ecoregions_sp.parquet",
        db_train_feat_groads_sp="output/train/feat/db_train_feat_groads_sp.parquet",
        db_train_feat_population_sp="output/train/feat/db_train_feat_population_sp.parquet"

    output:
        db_train_feat_merge_sptmpl="output/train/feat/db_train_feat_merge_sptmpl.qs"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"]),
        chr_train_feat_schedule_state_tmpl="output/train/schedule/list_train_feat_schedule_state_tmpl.qs"

    conda:
        "beethoven"

    script:
        "../scripts/c90_merge.R"

# --- Impute ---------------------------------------------------------------------------
rule prepare_train_feat_impute:
    input:
        db_train_feat_merge_sptmpl="output/train/feat/db_train_feat_merge_sptmpl.qs"

    output:
        chr_train_feat_yvar="output/train/feat/chr_train_feat_yvar.qs",
        chr_train_feat_dvar="output/train/feat/chr_train_feat_dvar.qs",
        chr_train_feat_xvar="output/train/feat/chr_train_feat_xvar.qs",
        list_train_feat_fits="output/train/feat/list_train_feat_fits.qs",
        db_train_feat_impute_sptmpl="output/train/feat/db_train_feat_impute_sptmpl.qs"

    conda:
        "beethoven"

    script:
        "../scripts/c91_impute.R"

# --- Split ----------------------------------------------------------------------------
rule prepare_train_feat_split:
    input:
        db_train_feat_impute_sptmpl="output/train/feat/db_train_feat_impute_sptmpl.qs",
        sf_train_sites_sp="output/train/sites/sf_train_sites_sp.qs"

    output:
        db_train_feat_split_sptmpl="output/train/feat/db_train_feat_split_sptmpl.qs",
        sf_train_sites_split_sp="output/train/sites/sf_train_sites_split_sp.qs",
        db_test_feat_split_sptmpl="output/test/feat/db_test_feat_split_sptmpl.qs",
        sf_test_sites_split_sp="output/test/sites/sf_test_sites_split_sp.qs"

    conda:
        "beethoven"

    script:
        "../scripts/c92_split.R"

# --------------------------------------------------------------------------------------
