################################################################################
# Merge all calculated covariates at unique AQS locations, fill time.

################################################################################
# Load libraries and source local functions.
library(beethoven)
library(amadeusdb)

################################################################################
# Import configured variables and inputs.
db_train_obs_aqs_sptmpl <- snakemake@input[["db_train_obs_aqs_sptmpl"]]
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
db_train_feat_sptmpl <- amadeusdb::join_covariates(
  input = db_train_obs_aqs_sptmpl,
  output = "output/train/feat/merge/",
  hourly = list(
    geos = db_train_feat_geos_sptmpl,
    hrrr = db_train_feat_hrrr_sptmpl,
    spacetime = db_train_feat_spacetime_sptmpl
  ),
  daily = list(
    hms = db_train_feat_hms_sptmpl
  ),
  static = list(
    gmted = db_train_feat_gmted_sp,
    koppengeiger = db_train_feat_koppengeiger_sp,
    ecoregions = db_train_feat_ecoregions_sp,
    groads = db_train_feat_groads_sp,
    population = db_train_feat_population_sp
  ),
  locs_id = "site_id",
  prefix = FALSE
)

################################################################################
qs2::qs_save(db_train_feat_sptmpl, snakemake@output[["db_train_feat_sptmpl"]])
