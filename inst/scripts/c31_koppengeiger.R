################################################################################
# Calculate Koppen Geiger covariates at unique AQS locations (spatial only).

################################################################################
# Load libraries and source local functions.
library(amadeus)

################################################################################
# Import configured variables and inputs.
chr_config_dir <- snakemake@params[["chr_config_dir"]]
sf_train_sites_sp <- qs2::qs_read(snakemake@input[["sf_train_sites_sp"]])

################################################################################
# Extract Koppen Geiger values at AQS locations.
df_train_feat_koppengeiger_sp <- amadeus::calculate_koppen_geiger(
  from = amadeus::process_koppen_geiger(
    path = file.path(
      chr_config_dir,
      "koppengeiger",
      "data_files",
      "Beck_KG_V1_present_0p0083.tif"
    )
  ),
  locs = sf_train_sites_sp,
  locs_id = "site_id",
  geom = FALSE
) |>
  dplyr::select(-description)

################################################################################
# Save data as .parquet file.
db_train_feat_koppengeiger_sp <- paste0(
  "output/train/feat/db_train_feat_koppengeiger_sp.parquet"
)
arrow::write_parquet(
  df_train_feat_koppengeiger_sp,
  db_train_feat_koppengeiger_sp
)

################################################################################
qs2::qs_save(
  db_train_feat_koppengeiger_sp,
  snakemake@output[["db_train_feat_koppengeiger_sp"]]
)
