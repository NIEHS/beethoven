################################################################################
# Calculate annual NLCD covariates at Uber H3 locations.

################################################################################
# Load libraries and source local functions.
library(amadeus)

################################################################################
# Import configured variables and inputs.
chr_config_dir <- snakemake@params[["chr_config_dir"]]
int_config_radii <- snakemake@params[["int_config_radii"]]
int_init_years <- qs2::qs_read(snakemake@input[["int_init_years"]])
sf_grid_sites_sp <- qs2::qs_read(snakemake@input[["sf_grid_sites_sp"]])
db_train_feat_nlcd_sptmpl <- qs2::qs_read(snakemake@input[[
  "db_train_feat_nlcd_sptmpl"
]])

################################################################################
# Match the annual training columns, including classes absent from grid buffers.
chr_nlcd_columns <- arrow::open_dataset(
  db_train_feat_nlcd_sptmpl,
  format = "parquet"
)$schema$names
dir.create("output/grid/feat/nlcd", recursive = TRUE, showWarnings = FALSE)

################################################################################
# Extract all radii and merge covariates separately for each year.
# Rebuild cached files when sites, radii, or source rasters change.
db_grid_feat_nlcd_sptmpl <- vapply(
  int_init_years,
  function(y) {
    chr_parquet <- file.path(
      "output/grid/feat/nlcd",
      sprintf("nlcd_%d0101_%d1231.parquet", y, y)
    )
    if (file.exists(chr_parquet)) {
      message("Skipping NLCD calculation for year: ", y)
      dt_nlcd <- data.table::as.data.table(arrow::read_parquet(chr_parquet))
    } else {
      message("Performing NLCD calculation for year: ", y)
      rast_nlcd <- amadeus::process_nlcd(
        path = file.path(chr_config_dir, "nlcd"),
        year = y
      )
      list_grid_feat_nlcd_radii <- lapply(
        int_config_radii,
        function(r) {
          amadeus::calculate_nlcd(
            from = rast_nlcd,
            locs = sf_grid_sites_sp,
            locs_id = "site_id",
            geom = FALSE,
            radius = r
          )
        }
      )
      dt_nlcd <- beethoven::reduce_merge(
        list_in = list_grid_feat_nlcd_radii,
        by = c("site_id", "time"),
        all.x = TRUE,
        all.y = TRUE
      ) |>
        data.table::as.data.table()
      data.table::setnames(dt_nlcd, "time", "year")
    }

    # Fill absent classes with zero while retaining existing missing values.
    chr_grid_columns <- names(dt_nlcd)
    for (j in setdiff(chr_nlcd_columns, chr_grid_columns)) {
      dt_nlcd[[j]] <- 0
    }
    dt_nlcd <- dt_nlcd[, chr_nlcd_columns, with = FALSE]
    if (
      !file.exists(chr_parquet) ||
        !identical(chr_grid_columns, chr_nlcd_columns)
    ) {
      arrow::write_parquet(dt_nlcd, chr_parquet)
    }
    chr_parquet
  },
  character(1)
)

################################################################################
# Save the annual Parquet paths as the QS manifest consumed by e99_merge.
qs2::qs_save(
  db_grid_feat_nlcd_sptmpl,
  snakemake@output[["db_grid_feat_nlcd_sptmpl"]]
)
