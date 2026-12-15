################################################################################
# Calculate NLCD covariates at unique AQS locations (spatial only).

################################################################################
# Load libraries and source local functions.
library(amadeus)

################################################################################
# Import configured variables and inputs.
chr_config_dir <- snakemake@params[["chr_config_dir"]]
int_config_radii <- snakemake@params[["int_config_radii"]]
int_init_years <- qs2::qs_read(snakemake@input[["int_init_years"]])
sf_train_sites_sp <- qs2::qs_read(snakemake@input[["sf_train_sites_sp"]])

################################################################################
# Extract all radii and merge covariates separately for each year.
list_train_feat_nlcd_annual <- lapply(
  int_init_years,
  function(y) {
    chr_parquet <- file.path(
      "output/train/feat/nlcd",
      sprintf("nlcd_%d0101_%d1231.parquet", y, y)
    )
    if (file.exists(chr_parquet)) {
      message("Skipping NLCD calculation for year: ", y)
      dt_nlcd <- data.table::as.data.table(arrow::read_parquet(chr_parquet))
      data.table::setnames(dt_nlcd, "year", "time")
      return(dt_nlcd)
    }
    message("Performing NLCD calculation for year: ", y)
    rast_nlcd <- amadeus::process_nlcd(
      path = file.path(chr_config_dir, "nlcd"),
      year = y
    )
    list_train_feat_nlcd_radii <- lapply(
      int_config_radii,
      function(r) {
        amadeus::calculate_nlcd(
          from = rast_nlcd,
          locs = sf_train_sites_sp,
          locs_id = "site_id",
          geom = FALSE,
          radius = r
        )
      }
    )
    beethoven::reduce_merge(
      list_in = list_train_feat_nlcd_radii,
      by = c("site_id", "time"),
      all.x = TRUE,
      all.y = TRUE
    )
  }
)

################################################################################
# Define common columns and create the annual output directory.
chr_nlcd_columns <- unique(unlist(
  lapply(list_train_feat_nlcd_annual, names),
  use.names = FALSE
))

################################################################################
# Align columns and save new or schema-updated annual Parquet files.
db_train_feat_nlcd_sptmpl <- vapply(
  seq_along(list_train_feat_nlcd_annual),
  function(i) {
    chr_parquet <- file.path(
      "output/train/feat/nlcd",
      sprintf("nlcd_%d0101_%d1231.parquet", int_init_years[i], int_init_years[i])
    )
    dt_nlcd <- list_train_feat_nlcd_annual[[i]]

    # Reuse existing files when their columns already match all requested years.
    if (
      file.exists(chr_parquet) && identical(names(dt_nlcd), chr_nlcd_columns)
    ) {
      return(chr_parquet)
    }

    # Add absent land-cover classes without replacing existing missing values.
    for (j in setdiff(chr_nlcd_columns, names(dt_nlcd))) {
      dt_nlcd[[j]] <- 0
    }
    data.table::setcolorder(dt_nlcd, chr_nlcd_columns)
    data.table::setnames(dt_nlcd, "time", "year")

    arrow::write_parquet(dt_nlcd, chr_parquet)
    chr_parquet
  },
  character(1)
)

################################################################################
# Save the annual Parquet paths as the QS manifest consumed by c99_merge.
qs2::qs_save(
  db_train_feat_nlcd_sptmpl,
  snakemake@output[["db_train_feat_nlcd_sptmpl"]]
)
