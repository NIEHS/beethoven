# --- Calendar initialization ----------------------------------------------------------
rule initiate_calendar:
    input:
        chr_config_file="config/config.yaml"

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
        # --- Feature batches ----------------------------------------------------------
        chr_feat_index_tmpl="output/init/chr_feat_index_tmpl.qs",
        list_feat_index_tmpl="output/init/list_feat_index_tmpl.qs",
        list_feat_stamp_tmpl="output/init/list_feat_stamp_tmpl.qs",
        chr_feat_stamp_tmpl="output/init/chr_feat_stamp_tmpl.qs",
        # --- Grid batches -------------------------------------------------------------
        chr_grid_index_tmpl="output/init/chr_grid_index_tmpl.qs",
        list_grid_index_tmpl="output/init/list_grid_index_tmpl.qs",
        list_grid_stamp_tmpl="output/init/list_grid_stamp_tmpl.qs",
        chr_grid_stamp_tmpl="output/init/chr_grid_stamp_tmpl.qs"

    params:
        int_config_batch240=config["int_config_batch240"],
        int_config_batch24=config["int_config_batch24"]

    conda:
        "beethoven"

    script:
        "../scripts/a02_batch.R"

# --------------------------------------------------------------------------------------
