# --- Grid -----------------------------------------------------------------------------
rule prepare_grid_sites:
    output:
        sf_grid_sites_sp="output/grid/sites/sf_grid_sites_sp.qs",
        dt_grid_sites_sp="output/grid/sites/dt_grid_sites_sp.qs"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"]),
        int_grid_res=lambda wildcards: config["int_grid_res"]

    conda:
        "beethoven"

    script:
        "../scripts/e00_grid.R"

# --- Hourly ---------------------------------------------------------------------------
# --- Grid -----------------------------------------------------------------------------
rule prepare_grid_time_sites:
    input:
        list_grid_index_tmpl="output/init/list_grid_index_tmpl.qs",
        chr_grid_stamp_tmpl="output/init/chr_grid_stamp_tmpl.qs",
        dt_grid_sites_sp="output/grid/sites/dt_grid_sites_sp.qs"

    output:
        db_grid_index_sptmpl="output/grid/index/db_grid_index_sptmpl.qs"

    conda:
        "beethoven"

    script:
        "../scripts/e01_grid.R"

# --- GEOS -----------------------------------------------------------------------------
rule prepare_grid_feat_geos:
    input:
        list_grid_index_tmpl="output/init/list_grid_index_tmpl.qs",
        chr_grid_stamp_tmpl="output/init/chr_grid_stamp_tmpl.qs",
        sf_grid_sites_sp="output/grid/sites/sf_grid_sites_sp.qs",
        list_dl_geos="output/download/list_dl_geos.qs",
        list_iter_geos="output/train/feat/list_iter_geos.qs"

    output:
        db_grid_feat_geos_sptmpl="output/grid/feat/db_grid_feat_geos_sptmpl.qs"

    threads: 100

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"])

    conda:
        "beethoven"

    script:
        "../scripts/e02_geos.R"

# --- HRRR -----------------------------------------------------------------------------
rule prepare_grid_feat_hrrr:
    input:
        list_grid_index_tmpl="output/init/list_grid_index_tmpl.qs",
        chr_grid_stamp_tmpl="output/init/chr_grid_stamp_tmpl.qs",
        sf_grid_sites_sp="output/grid/sites/sf_grid_sites_sp.qs",
        list_dl_hrrr="output/download/list_dl_hrrr.qs",
        list_iter_hrrr="output/train/feat/list_iter_hrrr.qs"

    output:
        db_grid_feat_hrrr_sptmpl="output/grid/feat/db_grid_feat_hrrr_sptmpl.qs"

    threads: 100

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"])

    conda:
        "beethoven"

    script:
        "../scripts/e03_hrrr.R"

# --- Daily ----------------------------------------------------------------------------
# --- HMS ------------------------------------------------------------------------------
rule prepare_grid_feat_hms:
    input:
        list_grid_index_tmpl="output/init/list_grid_index_tmpl.qs",
        chr_grid_stamp_tmpl="output/init/chr_grid_stamp_tmpl.qs",
        sf_grid_sites_sp="output/grid/sites/sf_grid_sites_sp.qs",
        list_dl_hms="output/download/list_dl_hms.qs"

    output:
        db_grid_feat_hms_sptmpl="output/grid/feat/db_grid_feat_hms_sptmpl.qs"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"])

    conda:
        "beethoven"

    script:
        "../scripts/e10_hms.R"

# --- Annual ---------------------------------------------------------------------------
# --- NLCD -----------------------------------------------------------------------------
rule prepare_grid_feat_nlcd:
    input:
        sf_grid_sites_sp="output/grid/sites/sf_grid_sites_sp.qs",
        int_init_years="output/init/int_init_years.qs",
        list_dl_nlcd="output/download/list_dl_nlcd.qs",
        db_train_feat_nlcd_sptmpl="output/train/feat/db_train_feat_nlcd_sptmpl.qs"

    output:
        db_grid_feat_nlcd_sptmpl="output/grid/feat/db_grid_feat_nlcd_sptmpl.qs"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"]),
        int_config_radii=config["int_config_radii"]

    conda:
        "beethoven"

    script:
        "../scripts/e20_nlcd.R"

# --- NEI ------------------------------------------------------------------------------
rule prepare_grid_feat_nei:
    input:
        sf_grid_sites_sp="output/grid/sites/sf_grid_sites_sp.qs",
        int_init_years="output/init/int_init_years.qs",
        list_dl_nei="output/download/list_dl_nei.qs"

    output:
        db_grid_feat_nei_sptmpl="output/grid/feat/db_grid_feat_nei_sptmpl.qs"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"])

    conda:
        "beethoven"

    script:
        "../scripts/e21_nei.R"

# --- TRI ------------------------------------------------------------------------------
rule prepare_grid_feat_tri:
    input:
        sf_grid_sites_sp="output/grid/sites/sf_grid_sites_sp.qs",
        int_init_years="output/init/int_init_years.qs",
        list_dl_tri="output/download/list_dl_tri.qs",
        list_train_feat_tri_pca="output/train/feat/tri/list_train_feat_tri_pca.qs"

    output:
        db_grid_feat_tri_sptmpl="output/grid/feat/db_grid_feat_tri_sptmpl.qs"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"]),
        int_config_radii=config["int_config_radii"]

    conda:
        "beethoven"

    script:
        "../scripts/e22_tri.R"
# --------------------------------------------------------------------------------------

# --- Static ---------------------------------------------------------------------------
# --- GMTED ----------------------------------------------------------------------------
rule prepare_grid_feat_gmted:
    input:
        sf_grid_sites_sp="output/grid/sites/sf_grid_sites_sp.qs",
        list_dl_gmted="output/download/list_dl_gmted.qs"

    output:
        db_grid_feat_gmted_sp="output/grid/feat/db_grid_feat_gmted_sp.parquet"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"]),
        int_config_radii=config["int_config_radii"]

    conda:
        "beethoven"

    script:
        "../scripts/e30_gmted.R"

# --- Koppen-Geiger --------------------------------------------------------------------
rule prepare_grid_feat_koppengeiger:
    input:
        sf_grid_sites_sp="output/grid/sites/sf_grid_sites_sp.qs",
        list_dl_koppengeiger="output/download/list_dl_koppengeiger.qs"

    output:
        db_grid_feat_koppengeiger_sp="output/grid/feat/db_grid_feat_koppengeiger_sp.parquet"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"])

    conda:
        "beethoven"

    script:
        "../scripts/e31_koppengeiger.R"

# --- Ecoregions -----------------------------------------------------------------------
rule prepare_grid_feat_ecoregions:
    input:
        sf_grid_sites_sp="output/grid/sites/sf_grid_sites_sp.qs",
        list_dl_ecoregions="output/download/list_dl_ecoregions.qs"

    output:
        db_grid_feat_ecoregions_sp="output/grid/feat/db_grid_feat_ecoregions_sp.parquet"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"])

    conda:
        "beethoven"

    script:
        "../scripts/e32_ecoregions.R"

# --- gROADS ---------------------------------------------------------------------------
rule prepare_grid_feat_groads:
    input:
        sf_grid_sites_sp="output/grid/sites/sf_grid_sites_sp.qs",
        list_dl_groads="output/download/list_dl_groads.qs"

    output:
        db_grid_feat_groads_sp="output/grid/feat/db_grid_feat_groads_sp.parquet"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"]),
        int_config_radii=config["int_config_radii"]

    conda:
        "beethoven"

    script:
        "../scripts/e33_groads.R"

# --- Population -----------------------------------------------------------------------
rule prepare_grid_feat_population:
    input:
        sf_grid_sites_sp="output/grid/sites/sf_grid_sites_sp.qs",
        list_dl_population="output/download/list_dl_population.qs"

    output:
        db_grid_feat_population_sp="output/grid/feat/db_grid_feat_population_sp.parquet"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"]),
        int_config_radii=config["int_config_radii"]

    conda:
        "beethoven"

    script:
        "../scripts/e34_population.R"

# --- Derived --------------------------------------------------------------------------
# --- Spacetime ------------------------------------------------------------------------
rule prepare_grid_feat_spacetime:
    input:
        chr_init_dates="output/init/chr_init_dates.qs",
        list_grid_index_tmpl="output/init/list_grid_index_tmpl.qs",
        chr_grid_stamp_tmpl="output/init/chr_grid_stamp_tmpl.qs",
        sf_grid_sites_sp="output/grid/sites/sf_grid_sites_sp.qs"

    output:
        db_grid_feat_spacetime_sptmpl="output/grid/feat/db_grid_feat_spacetime_sptmpl.qs"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"])

    conda:
        "beethoven"

    script:
        "../scripts/e40_spacetime.R"

# --- Merge ----------------------------------------------------------------------------
rule prepare_grid_feat_merge:
    input:
        chr_grid_stamp_tmpl="output/init/chr_grid_stamp_tmpl.qs",
        db_grid_index_sptmpl="output/grid/index/db_grid_index_sptmpl.qs",
        db_grid_feat_geos_sptmpl="output/grid/feat/db_grid_feat_geos_sptmpl.qs",
        db_grid_feat_hrrr_sptmpl="output/grid/feat/db_grid_feat_hrrr_sptmpl.qs",
        db_grid_feat_hms_sptmpl="output/grid/feat/db_grid_feat_hms_sptmpl.qs",
        db_grid_feat_spacetime_sptmpl="output/grid/feat/db_grid_feat_spacetime_sptmpl.qs",
        db_grid_feat_nlcd_sptmpl="output/grid/feat/db_grid_feat_nlcd_sptmpl.qs",
        db_grid_feat_nei_sptmpl="output/grid/feat/db_grid_feat_nei_sptmpl.qs",
        db_grid_feat_tri_sptmpl="output/grid/feat/db_grid_feat_tri_sptmpl.qs",
        db_grid_feat_gmted_sp="output/grid/feat/db_grid_feat_gmted_sp.parquet",
        db_grid_feat_koppengeiger_sp="output/grid/feat/db_grid_feat_koppengeiger_sp.parquet",
        db_grid_feat_ecoregions_sp="output/grid/feat/db_grid_feat_ecoregions_sp.parquet",
        db_grid_feat_groads_sp="output/grid/feat/db_grid_feat_groads_sp.parquet",
        db_grid_feat_population_sp="output/grid/feat/db_grid_feat_population_sp.parquet"

    output:
        db_grid_feat_merge_sptmpl="output/grid/feat/db_grid_feat_merge_sptmpl.qs"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"])

    conda:
        "beethoven"

    script:
        "../scripts/e90_merge.R"

# --- Impute ---------------------------------------------------------------------------
rule prepare_grid_feat_impute:
    input:
        db_grid_feat_merge_sptmpl="output/grid/feat/db_grid_feat_merge_sptmpl.qs",
        chr_train_feat_dvar="output/train/feat/chr_train_feat_dvar.qs",
        chr_train_feat_xvar="output/train/feat/chr_train_feat_xvar.qs",
        list_train_feat_fits="output/train/feat/list_train_feat_fits.qs"

    output:
        db_grid_feat_impute_sptmpl="output/grid/feat/db_grid_feat_impute_sptmpl.qs"

    params:
        int_grid_impute_batch=50000

    conda:
        "beethoven"

    script:
        "../scripts/e91_impute.R"

# --------------------------------------------------------------------------------------
