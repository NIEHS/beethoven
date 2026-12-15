# --- Hourly ---------------------------------------------------------------------------
# --- AQS ------------------------------------------------------------------------------
rule download_aqs:
    input:
        int_init_years="output/init/int_init_years.qs"

    output:
        list_dl_aqs="output/download/list_dl_aqs.qs"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"])

    conda:
        "beethoven"

    script:
        "../scripts/b01_aqs.R"

# --- GEOS -----------------------------------------------------------------------------
rule download_geos:
    input:
        chr_init_dates="output/init/chr_init_dates.qs"

    output:
        list_dl_geos="output/download/list_dl_geos.qs"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"])

    conda:
        "beethoven"

    script:
        "../scripts/b02_geos.R"

# --- HRRR -----------------------------------------------------------------------------
rule download_hrrr:
    input:
        chr_init_dates="output/init/chr_init_dates.qs"

    output:
        list_dl_hrrr="output/download/list_dl_hrrr.qs"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"])

    conda:
        "beethoven"

    script:
        "../scripts/b03_hrrr.R"

# --- Daily ----------------------------------------------------------------------------
# --- HMS ------------------------------------------------------------------------------
rule download_hms:
    input:
        chr_init_dates="output/init/chr_init_dates.qs"

    output:
        list_dl_hms="output/download/list_dl_hms.qs"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"])

    conda:
        "beethoven"

    script:
        "../scripts/b10_hms.R"

# --- Annual ---------------------------------------------------------------------------
# --- NLCD -----------------------------------------------------------------------------
rule download_nlcd:
    input:
        int_init_years="output/init/int_init_years.qs"

    output:
        list_dl_nlcd="output/download/list_dl_nlcd.qs"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"])

    conda:
        "beethoven"

    script:
        "../scripts/b20_nlcd.R"

# --- NEI ------------------------------------------------------------------------------
rule download_nei:
    input:
        int_init_years="output/init/int_init_years.qs"

    output:
        list_dl_nei="output/download/list_dl_nei.qs"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"])

    conda:
        "beethoven"

    script:
        "../scripts/b21_nei.R"

# --- TRI ------------------------------------------------------------------------------
rule download_tri:
    input:
        int_init_years="output/init/int_init_years.qs"

    output:
        list_dl_tri="output/download/list_dl_tri.qs"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"])

    conda:
        "beethoven"

    script:
        "../scripts/b22_tri.R"
# --------------------------------------------------------------------------------------

# --- Static ---------------------------------------------------------------------------
# --- GMTED ----------------------------------------------------------------------------
rule download_gmted:
    input:
        chr_init_dates=ancient("output/init/chr_init_dates.qs")

    output:
        list_dl_gmted="output/download/list_dl_gmted.qs"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"])

    conda:
        "beethoven"

    script:
        "../scripts/b30_gmted.R"

# --- Koppen-Geiger --------------------------------------------------------------------
rule download_koppengeiger:
    input:
        chr_init_dates=ancient("output/init/chr_init_dates.qs")

    output:
        list_dl_koppengeiger="output/download/list_dl_koppengeiger.qs"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"])

    conda:
        "beethoven"

    script:
        "../scripts/b31_koppengeiger.R"

# --- Ecoregions -----------------------------------------------------------------------
rule download_ecoregions:
    input:
        chr_init_dates=ancient("output/init/chr_init_dates.qs")

    output:
        list_dl_ecoregions="output/download/list_dl_ecoregions.qs"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"])

    conda:
        "beethoven"

    script:
        "../scripts/b32_ecoregions.R"

# --- gROADS ---------------------------------------------------------------------------
rule download_groads:
    input:
        chr_init_dates=ancient("output/init/chr_init_dates.qs")

    output:
        list_dl_groads="output/download/list_dl_groads.qs"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"])

    conda:
        "beethoven"

    script:
        "../scripts/b33_groads.R"

# --- Population -----------------------------------------------------------------------
rule download_population:
    input:
        chr_init_dates=ancient("output/init/chr_init_dates.qs")

    output:
        list_dl_population="output/download/list_dl_population.qs"

    params:
        chr_config_dir=os.path.join(os.environ["HOME"], config["chr_config_dir"])

    conda:
        "beethoven"

    script:
        "../scripts/b34_population.R"

# --------------------------------------------------------------------------------------

