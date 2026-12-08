# --- Hourly ---------------------------------------------------------------------------
# --- AQS ------------------------------------------------------------------------------
rule prepare_train_obs_aqs:
    input:
        chr_init_dates="output/init/chr_init_dates.qs",
        list_init_stamp_tmpl="output/init/list_init_stamp_tmpl.qs",
        chr_init_stamp_tmpl="output/init/chr_init_stamp_tmpl.qs",
        list_dl_aqs="output/download/list_dl_aqs.qs",
        list_dl_geos=ancient("output/download/list_dl_geos.qs"),
        list_dl_hrrr=ancient("output/download/list_dl_hrrr.qs"),
        list_dl_hms=ancient("output/download/list_dl_hms.qs"),
        list_dl_gmted=ancient("output/download/list_dl_gmted.qs"),
        list_dl_koppengeiger=ancient("output/download/list_dl_koppengeiger.qs"),
        list_dl_ecoregions=ancient("output/download/list_dl_ecoregions.qs"),
        list_dl_groads=ancient("output/download/list_dl_groads.qs"),
        list_dl_population=ancient("output/download/list_dl_population.qs"),

    output:
        sf_train_sites_sp="output/train/sites/sf_train_sites_sp.qs",
        db_train_obs_aqs_sptmpl="output/train/feat/db_train_obs_aqs_sptmpl.qs"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"])

    conda:
        "beethoven"

    script:
        "../scripts/c01_aqs.R"

# --- GEOS -----------------------------------------------------------------------------
rule prepare_train_feat_geos:
    input:
        list_init_index_tmpl="output/init/list_init_index_tmpl.qs",
        chr_init_stamp_tmpl="output/init/chr_init_stamp_tmpl.qs",
        sf_train_sites_sp="output/train/sites/sf_train_sites_sp.qs",
        list_dl_geos="output/download/list_dl_geos.qs"

    output:
        db_train_feat_geos_sptmpl="output/train/feat/db_train_feat_geos_sptmpl.qs",
        list_iter_geos="output/train/feat/list_iter_geos.qs"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"])

    conda:
        "beethoven"

    script:
        "../scripts/c02_geos.R"

# --- HRRR -----------------------------------------------------------------------------
rule prepare_train_feat_hrrr:
    input:
        list_init_index_tmpl="output/init/list_init_index_tmpl.qs",
        chr_init_stamp_tmpl="output/init/chr_init_stamp_tmpl.qs",
        sf_train_sites_sp="output/train/sites/sf_train_sites_sp.qs",
        list_dl_hrrr="output/download/list_dl_hrrr.qs"

    output:
        db_train_feat_hrrr_sptmpl="output/train/feat/db_train_feat_hrrr_sptmpl.qs",
        list_iter_hrrr="output/train/feat/list_iter_hrrr.qs"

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
        list_init_index_tmpl="output/init/list_init_index_tmpl.qs",
        chr_init_stamp_tmpl="output/init/chr_init_stamp_tmpl.qs",
        sf_train_sites_sp="output/train/sites/sf_train_sites_sp.qs",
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
        list_init_index_tmpl="output/init/list_init_index_tmpl.qs",
        chr_init_stamp_tmpl="output/init/chr_init_stamp_tmpl.qs",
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
rule prepare_train_feat:
    input:
        chr_init_stamp_tmpl="output/init/chr_init_stamp_tmpl.qs",
        db_train_obs_aqs_sptmpl="output/train/feat/db_train_obs_aqs_sptmpl.qs",
        db_train_feat_geos_sptmpl="output/train/feat/db_train_feat_geos_sptmpl.qs",
        db_train_feat_hrrr_sptmpl="output/train/feat/db_train_feat_hrrr_sptmpl.qs",
        db_train_feat_hms_sptmpl="output/train/feat/db_train_feat_hms_sptmpl.qs",
        db_train_feat_spacetime_sptmpl="output/train/feat/db_train_feat_spacetime_sptmpl.qs",
        db_train_feat_gmted_sp="output/train/feat/db_train_feat_gmted_sp.qs",
        db_train_feat_koppengeiger_sp="output/train/feat/db_train_feat_koppengeiger_sp.parquet",
        db_train_feat_ecoregions_sp="output/train/feat/db_train_feat_ecoregions_sp.parquet",
        db_train_feat_groads_sp="output/train/feat/db_train_feat_groads_sp.parquet",
        db_train_feat_population_sp="output/train/feat/db_train_feat_population_sp.parquet"

    output:
        db_train_feat_sptmpl="output/train/feat/db_train_feat_sptmpl.qs"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"])

    conda:
        "beethoven"

    script:
        "../scripts/c99_merge.R"

# --------------------------------------------------------------------------------------
