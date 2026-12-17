################################################################################
# Merge all calculated covariates at unique AQS locations, fill time.

################################################################################
# Load libraries and source local functions.
library(beethoven)
library(amadeusdb)

################################################################################
# Import configured variables and inputs.
chr_init_dates <- qs2::qs_read(snakemake@input[["chr_init_dates"]])
sf_train_sites_sp <- qs2::qs_read(snakemake@input[["sf_train_sites_sp"]])
chr_train_feat_schedule_state_tmpl <- snakemake@params[[
  "chr_train_feat_schedule_state_tmpl"
]]
list_train_feat_schedule_state_tmpl <- qs2::qs_read(
  chr_train_feat_schedule_state_tmpl
)
chr_feat_stamp_tmpl <- qs2::qs_read(snakemake@input[["chr_feat_stamp_tmpl"]])
db_train_obs_aqs_sptmpl <- qs2::qs_read(snakemake@input[[
  "db_train_obs_aqs_sptmpl"
]])
db_train_feat_geos_sptmpl <- qs2::qs_read(snakemake@input[[
  "db_train_feat_geos_sptmpl"
]])
db_train_feat_hrrr_sptmpl <- qs2::qs_read(snakemake@input[[
  "db_train_feat_hrrr_sptmpl"
]])
db_train_feat_hms_sptmpl <- qs2::qs_read(snakemake@input[[
  "db_train_feat_hms_sptmpl"
]])
db_train_feat_spacetime_sptmpl <- qs2::qs_read(snakemake@input[[
  "db_train_feat_spacetime_sptmpl"
]])
db_train_feat_nlcd_sptmpl <- qs2::qs_read(snakemake@input[[
  "db_train_feat_nlcd_sptmpl"
]])
db_train_feat_nei_sptmpl <- qs2::qs_read(snakemake@input[[
  "db_train_feat_nei_sptmpl"
]])
db_train_feat_tri_sptmpl <- qs2::qs_read(snakemake@input[[
  "db_train_feat_tri_sptmpl"
]])
db_train_feat_gmted_sp <- qs2::qs_read(snakemake@input[[
  "db_train_feat_gmted_sp"
]])
db_train_feat_koppengeiger_sp <- snakemake@input[[
  "db_train_feat_koppengeiger_sp"
]]
db_train_feat_ecoregions_sp <- snakemake@input[[
  "db_train_feat_ecoregions_sp"
]]
db_train_feat_groads_sp <- snakemake@input[[
  "db_train_feat_groads_sp"
]]
db_train_feat_population_sp <- snakemake@input[[
  "db_train_feat_population_sp"
]]

################################################################################
# Merge hourly, daily, annual, and static inputs one batch at a time.
db_train_feat_merge_sptmpl <- unlist(
  lapply(
    chr_feat_stamp_tmpl,
    function(x) {
      message("Merging training batch: ", x)
      amadeusdb::join_covariates(
        input = db_train_obs_aqs_sptmpl[[x]],
        output = file.path("output/train/feat/merge", x),
        hourly = list(
          geos = db_train_feat_geos_sptmpl[[x]],
          hrrr = db_train_feat_hrrr_sptmpl[[x]],
          spacetime = db_train_feat_spacetime_sptmpl[[x]]
        ),
        daily = list(
          hms = db_train_feat_hms_sptmpl[[x]]
        ),
        annual = list(
          nlcd = db_train_feat_nlcd_sptmpl,
          nei = db_train_feat_nei_sptmpl,
          tri = db_train_feat_tri_sptmpl
        ),
        static = list(
          gmted = db_train_feat_gmted_sp,
          koppengeiger = db_train_feat_koppengeiger_sp,
          ecoregions = db_train_feat_ecoregions_sp,
          groads = db_train_feat_groads_sp,
          population = db_train_feat_population_sp
        ),
        locs_id = "site_id",
        prefix = FALSE,
        na_omit = FALSE
      )
    }
  ),
  use.names = FALSE
)

################################################################################
qs2::qs_save(
  db_train_feat_merge_sptmpl,
  snakemake@output[["db_train_feat_merge_sptmpl"]]
)

################################################################################
# Advance the completed baseline only after every source and final join succeed.
list_train_feat_schedule_state_tmpl$completed <- list(
  sites = sf_train_sites_sp,
  dates = sort(unique(chr_init_dates))
)
chr_state_temporary <- tempfile(
  "state_",
  tmpdir = dirname(chr_train_feat_schedule_state_tmpl)
)
qs2::qs_save(list_train_feat_schedule_state_tmpl, chr_state_temporary)
file.rename(
  chr_state_temporary,
  chr_train_feat_schedule_state_tmpl
)
