################################################################################
# Calculate SEDAC Population covariates at unique AQS locations (spatial only).

################################################################################
# Load libraries and source local functions.
library(amadeus)

################################################################################
# Import configured variables and inputs.
chr_config_dir <- snakemake@params[["chr_config_dir"]]
int_config_radii <- snakemake@params[["int_config_radii"]]
sf_train_sites_sp <- qs2::qs_read(snakemake@input[["sf_train_sites_sp"]])

################################################################################
# Extract Population values at AQS locations.
list_train_feat_population_sp <- lapply(
  int_config_radii,
  function(x) {
    amadeus::calculate_population(
      from = amadeus::process_population(
        path = file.path(
          chr_config_dir,
          "population",
          "data_files",
          paste0(
            "gpw_v4_population_density_adjusted_to_",
            "2015_unwpp_country_totals_rev11_2020_30_sec.tif"
          )
        )
      ),
      locs = sf_train_sites_sp,
      locs_id = "site_id",
      geom = FALSE,
      radius = x
    )
  }
)
dt_train_feat_population_sp <- beethoven::reduce_merge(
  list_in = list_train_feat_population_sp,
  by = "site_id",
  all.x = TRUE,
  all.y = TRUE
)

################################################################################
# Save data as .parquet file.
db_train_feat_population_sp <- paste0(
  "output/train/feat/db_train_feat_population_sp.paquet"
)
arrow::write_parquet(dt_train_feat_population_sp, db_train_feat_population_sp)

################################################################################
qs2::qs_save(
  db_train_feat_population_sp,
  snakemake@output[["db_train_feat_population_sp"]]
)
