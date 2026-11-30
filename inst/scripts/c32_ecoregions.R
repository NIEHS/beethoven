################################################################################
# Calculate Ecoregions covariates at unique AQS locations (spatial only).

################################################################################
# Load libraries and source local functions.
library(amadeus)

################################################################################
# Import configured variables and inputs.
chr_config_dir <- snakemake@params[["chr_config_dir"]]
sf_train_sites_sp <- qs2::qs_read(snakemake@input[["sf_train_sites_sp"]])

################################################################################
# Extract Ecoregions values at AQS locations.
df_train_feat_ecoregions_sp <- amadeus::calculate_ecoregion(
  from = amadeus::process_ecoregion(
    path = file.path(
      chr_config_dir,
      "ecoregions",
      "data_files",
      "us_eco_l3_state_boundaries.shp"
    )
  ),
  locs = sf_train_sites_sp,
  locs_id = "site_id"
) |>
  dplyr::select(-description)

################################################################################
# Save data as .parquet file.
db_train_feat_ecoregions_sp <- paste0(
  "output/train/feat/db_train_feat_ecoregions_sp.parquet"
)
arrow::write_parquet(df_train_feat_ecoregions_sp, db_train_feat_ecoregions_sp)

################################################################################
qs2::qs_save(
  db_train_feat_ecoregions_sp,
  snakemake@output[["db_train_feat_ecoregions_sp"]]
)
