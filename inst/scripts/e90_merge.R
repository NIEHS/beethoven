################################################################################
# Merge all calculated covariates at Uber H3 locations.

################################################################################
# Load libraries and source local functions.
library(beethoven)
library(amadeusdb)

################################################################################
# Import configured variables and inputs.
chr_grid_stamp_tmpl <- qs2::qs_read(snakemake@input[["chr_grid_stamp_tmpl"]])
db_grid_index_sptmpl <- qs2::qs_read(snakemake@input[["db_grid_index_sptmpl"]])
db_grid_feat_geos_sptmpl <- qs2::qs_read(snakemake@input[[
  "db_grid_feat_geos_sptmpl"
]])
db_grid_feat_hrrr_sptmpl <- qs2::qs_read(snakemake@input[[
  "db_grid_feat_hrrr_sptmpl"
]])
db_grid_feat_hms_sptmpl <- qs2::qs_read(snakemake@input[[
  "db_grid_feat_hms_sptmpl"
]])
db_grid_feat_spacetime_sptmpl <- qs2::qs_read(snakemake@input[[
  "db_grid_feat_spacetime_sptmpl"
]])
db_grid_feat_nlcd_sptmpl <- qs2::qs_read(snakemake@input[[
  "db_grid_feat_nlcd_sptmpl"
]])
db_grid_feat_nei_sptmpl <- qs2::qs_read(snakemake@input[[
  "db_grid_feat_nei_sptmpl"
]])
db_grid_feat_tri_sptmpl <- qs2::qs_read(snakemake@input[[
  "db_grid_feat_tri_sptmpl"
]])
db_grid_feat_gmted_sp <- snakemake@input[[
  "db_grid_feat_gmted_sp"
]]
db_grid_feat_koppengeiger_sp <- snakemake@input[[
  "db_grid_feat_koppengeiger_sp"
]]
db_grid_feat_ecoregions_sp <- snakemake@input[[
  "db_grid_feat_ecoregions_sp"
]]
db_grid_feat_groads_sp <- snakemake@input[[
  "db_grid_feat_groads_sp"
]]
db_grid_feat_population_sp <- snakemake@input[[
  "db_grid_feat_population_sp"
]]

################################################################################
# Merge hourly, daily, annual, and static inputs one batch at a time.
db_grid_feat_merge_sptmpl <- unlist(
  lapply(
    chr_grid_stamp_tmpl,
    function(x) {
      message("Merging grid batch: ", x)
      amadeusdb::join_covariates(
        input = db_grid_index_sptmpl[[x]],
        output = file.path("output/grid/feat/merge", x),
        hourly = list(
          geos = db_grid_feat_geos_sptmpl[[x]],
          hrrr = db_grid_feat_hrrr_sptmpl[[x]],
          spacetime = db_grid_feat_spacetime_sptmpl[[x]]
        ),
        daily = list(
          hms = db_grid_feat_hms_sptmpl[[x]]
        ),
        annual = list(
          nlcd = db_grid_feat_nlcd_sptmpl,
          nei = db_grid_feat_nei_sptmpl,
          tri = db_grid_feat_tri_sptmpl
        ),
        static = list(
          gmted = db_grid_feat_gmted_sp,
          koppengeiger = db_grid_feat_koppengeiger_sp,
          ecoregions = db_grid_feat_ecoregions_sp,
          groads = db_grid_feat_groads_sp,
          population = db_grid_feat_population_sp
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
  db_grid_feat_merge_sptmpl,
  snakemake@output[["db_grid_feat_merge_sptmpl"]]
)
