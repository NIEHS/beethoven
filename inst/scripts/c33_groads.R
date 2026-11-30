################################################################################
# Calculate SEDAC gRoads covariates at unique AQS locations (spatial only).

################################################################################
# Load libraries and source local functions.
library(amadeus)

################################################################################
# Import configured variables and inputs.
chr_config_dir <- snakemake@params[["chr_config_dir"]]
int_config_radii <- snakemake@params[["int_config_radii"]]
sf_train_sites_sp <- qs2::qs_read(snakemake@input[["sf_train_sites_sp"]])

################################################################################
# Extract gRoads values at AQS locations.
list_train_feat_groads_sp <- lapply(
  int_config_radii,
  function(x) {
    amadeus::calculate_groads(
      from = amadeus::process_groads(
        path = file.path(
          chr_config_dir,
          "groads",
          "data_files",
          "groads-v1-americas-gdb",
          "gROADS-v1-americas.gdb"
        )
      ),
      locs = sf_train_sites_sp,
      locs_id = "site_id",
      geom = FALSE,
      radius = x
    ) |>
      dplyr::select(-description)
  }
)
dt_train_feat_groads_sp <- beethoven::reduce_merge(
  list_in = list_train_feat_groads_sp,
  by = "site_id",
  all.x = TRUE,
  all.y = TRUE
)

################################################################################
# Save data as .parquet file.
db_train_feat_groads_sp <- paste0(
  "output/train/feat/db_train_feat_groads_sp.parquet"
)
arrow::write_parquet(dt_train_feat_groads_sp, db_train_feat_groads_sp)

################################################################################
qs2::qs_save(
  db_train_feat_groads_sp,
  snakemake@output[["db_train_feat_groads_sp"]]
)
