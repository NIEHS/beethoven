################################################################################
# Calculate hourly GEOS covariates at H3 grid locations.

################################################################################
# Load libraries and source local functions.
library(amadeusdb)

################################################################################
# Import configured variables and inputs.
chr_config_dir <- snakemake@params[["chr_config_dir"]]
list_grid_index_tmpl <- qs2::qs_read(snakemake@input[["list_grid_index_tmpl"]])
chr_grid_stamp_tmpl <- qs2::qs_read(snakemake@input[["chr_grid_stamp_tmpl"]])
sf_grid_sites_sp <- qs2::qs_read(snakemake@input[["sf_grid_sites_sp"]])
list_iter_geos <- qs2::qs_read(snakemake@input[["list_iter_geos"]])

################################################################################
# Dynamic load of GDAL library to be used by SedonaDB.
dyn.load(
  file.path(Sys.getenv("HOME"), ".conda/envs/beethoven/lib/libgdal.so.39"),
  local = FALSE,
  now = TRUE
)

################################################################################
# Match Sedona query partitions to the threads allocated by Snakemake.
invisible(sedonadb::sd_collect(sedonadb::sd_sql(sprintf(
  "SET datafusion.execution.target_partitions = %d",
  as.integer(snakemake@threads)
))))

################################################################################
# Extract and join GEOS variables within each initialized time batch.
list_grid_feat_geos_sptmpl <- lapply(
  seq_along(list_grid_index_tmpl),
  function(x) {
    # Reuse existing joined Parquet files for this batch.
    chr_join_dir <- file.path(
      "output/grid/feat/geos/join",
      chr_grid_stamp_tmpl[x]
    )
    chr_join_parquet <- list.files(
      chr_join_dir,
      pattern = "\\.parquet$",
      full.names = TRUE,
      recursive = TRUE
    )
    if (length(chr_join_parquet) > 0L) {
      message("Skipping existing GEOS join batch ", x)
      return(chr_join_parquet)
    }
    # Extract or reuse raw GEOS variables for this batch.
    chr_batch_hours <- list_grid_index_tmpl[[x]]
    chr_batch_dates <- unique(substr(chr_batch_hours, 1L, 10L))
    message("Processing GEOS batch ", x, "/", length(list_grid_index_tmpl))
    list_batch_geos <- lapply(
      list_iter_geos,
      function(y) {
        amadeusdb::sedona_geos(
          date = beethoven::fl_dates(chr_batch_dates),
          input = file.path(chr_config_dir, "geos", y$asset),
          output = "output/grid/feat/geos/raw/",
          variable = y$variable,
          locs = sf_grid_sites_sp,
          locs_id = "site_id",
          batch = length(chr_batch_hours),
          radius = 0L
        )
      }
    )
    names(list_batch_geos) <- vapply(
      list_iter_geos,
      `[[`,
      character(1),
      "variable"
    )
    # Join variables and return the newly written Parquet paths.
    amadeusdb::join_variables(
      input = list_batch_geos,
      output = chr_join_dir,
      by = c("site_id", "time", "level")
    )
  }
)
names(list_grid_feat_geos_sptmpl) <- chr_grid_stamp_tmpl

################################################################################
# Save the named list of joined Parquet paths for downstream batch merging.
qs2::qs_save(
  list_grid_feat_geos_sptmpl,
  snakemake@output[["db_grid_feat_geos_sptmpl"]]
)
