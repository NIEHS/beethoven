# --- Calendar initialization ----------------------------------------------------------
rule initiate_calendar:
    output:
        chr_init_dates="output/init/chr_init_dates.qs",
        int_init_years="output/init/int_init_years.qs",
        list_init_dates="output/init/list_init_dates.qs",
        list_init_datesj="output/init/list_init_datesj.qs"

    params:
        chr_config_datestart=config["chr_config_daterange"]["start"],
        chr_config_dateend=config["chr_config_daterange"]["end"]

    conda:
        "beethoven"

    script:
        "../scripts/a01_calendar.R"

# --- Batch initialization -------------------------------------------------------------
rule initiate_batch:
    input:
        chr_init_dates="output/init/chr_init_dates.qs"

    output:
        chr_init_index_tmpl="output/init/chr_init_index_tmpl.qs",
        list_init_index_tmpl="output/init/list_init_index_tmpl.qs",
        list_init_stamp_tmpl="output/init/list_init_stamp_tmpl.qs",
        chr_init_stamp_tmpl="output/init/chr_init_stamp_tmpl.qs"

    params:
        int_config_batchhours=config["int_config_batchhours"]

    conda:
        "beethoven"

    script:
        "../scripts/a02_batch.R"

# --------------------------------------------------------------------------------------
