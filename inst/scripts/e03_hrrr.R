################################################################################
# Calculate hourly HRRR covariates at H3 grid locations.

################################################################################
# Load libraries and source local functions.
library(amadeus)
library(beethoven)

################################################################################
# Import configured variables and inputs.
chr_config_dir <- snakemake@params[["chr_config_dir"]]
list_grid_index_tmpl <- qs2::qs_read(snakemake@input[["list_grid_index_tmpl"]])
chr_grid_stamp_tmpl <- qs2::qs_read(snakemake@input[["chr_grid_stamp_tmpl"]])
sf_grid_sites_sp <- qs2::qs_read(snakemake@input[["sf_grid_sites_sp"]])
list_iter_hrrr <- qs2::qs_read(snakemake@input[["list_iter_hrrr"]])

################################################################################
# Define GDAL directory and limit internal library threads per worker.
chr_gdal <- path.expand("~/.conda/envs/beethoven/share/gdal")
Sys.setenv(
  GDAL_DATA = chr_gdal,
  GRIB_RESOURCE_DIR = chr_gdal,
  OMP_NUM_THREADS = "1",
  OPENBLAS_NUM_THREADS = "1",
  MKL_NUM_THREADS = "1",
  GDAL_NUM_THREADS = "1"
)

################################################################################
# Match Sedona query partitions to the threads allocated by Snakemake.
invisible(sedonadb::sd_collect(sedonadb::sd_sql(sprintf(
  "SET datafusion.execution.target_partitions = %d",
  as.integer(snakemake@threads)
))))

################################################################################
# Bypass expensive per-row timestamp validation.
utils::assignInNamespace(
  x = "calc_check_time",
  value = function(covar, POSIXt = TRUE) invisible(TRUE), # nolint
  ns = "amadeus"
)

################################################################################
# Map the shared HRRR variables to metadata short names.
df_hrrr_metadata <- amadeus:::metadata_hrrr(accumulation = 1L)

################################################################################
# Extract and join HRRR variables within each initialized time batch.
# Bound the extraction pool by the largest batch's requested hourly layers.
int_ndaemons <- min(
  as.integer(snakemake@threads),
  max(lengths(list_grid_index_tmpl))
)
mirai::daemons(int_ndaemons)
list_grid_feat_hrrr_sptmpl <- lapply(
  seq_along(list_grid_index_tmpl),
  function(x) {
    # Reuse existing joined Parquet files for this batch.
    chr_join_dir <- file.path(
      "output/grid/feat/hrrr/join",
      chr_grid_stamp_tmpl[x]
    )
    chr_join_parquet <- list.files(
      chr_join_dir,
      pattern = "\\.parquet$",
      full.names = TRUE,
      recursive = TRUE
    )
    if (length(chr_join_parquet) > 0L) {
      message("Skipping existing HRRR join batch ", x)
      return(chr_join_parquet)
    }
    # Extract or reuse raw HRRR variables for this batch.
    df_times <- data.frame(
      time = as.POSIXct(
        list_grid_index_tmpl[[x]],
        format = "%Y-%m-%d %H:%M:%S",
        tz = "UTC"
      )
    )
    df_times$tchar <- format(df_times$time, "%Y%m%d%H%M", tz = "UTC")
    message("Processing HRRR batch ", x, "/", length(list_grid_index_tmpl))
    list_batch_hrrr <- lapply(
      list_iter_hrrr,
      function(y) {
        chr_parquet <- amadeusdb::batch_prep(
          df = df_times,
          batch = list(seq_len(nrow(df_times))),
          output = "output/grid/feat/hrrr/raw/",
          source = "hrrr",
          variable = df_hrrr_metadata$short_name[
            match(y$variable, df_hrrr_metadata$layer_name)
          ],
          time_id = "tchar"
        )
        if (length(chr_parquet) == 1L && file.exists(chr_parquet)) {
          message("Skipping calculation for variable: ", y$variable)
        } else {
          message("Performing calculation for variable: ", y$variable)
          # f01's first valid hour can come from the previous day's last cycle.
          chr_source_dates <- as.character(as.Date(
            beethoven::fl_dates(df_times$time - 3600 * y$forecast_hour),
            tz = "UTC"
          ))
          df_y <- amadeus:::calculate_hrrr(
            from = amadeus:::process_hrrr(
              date = chr_source_dates,
              path = file.path(chr_config_dir, "hrrr", "conus"),
              variable = y$variable,
              forecast_hour = y$forecast_hour,
              accumulation = 1L
            ),
            locs = sf_grid_sites_sp,
            locs_id = "site_id",
            radius = 0L
          )
          # Date-based reads may include hours outside this batch.
          df_y <- df_y[df_y$time %in% df_times$time, , drop = FALSE]
          df_y$level <- NULL
          arrow::write_parquet(df_y, chr_parquet)
        }
        chr_parquet
      }
    )
    names(list_batch_hrrr) <- vapply(
      list_iter_hrrr,
      `[[`,
      character(1),
      "variable"
    )
    # Join variables and return the newly written Parquet paths.
    amadeusdb::join_variables(
      input = list_batch_hrrr,
      output = chr_join_dir,
      by = c("site_id", "time")
    )
  }
)
mirai::daemons(0)
names(list_grid_feat_hrrr_sptmpl) <- chr_grid_stamp_tmpl

################################################################################
qs2::qs_save(
  list_grid_feat_hrrr_sptmpl,
  snakemake@output[["db_grid_feat_hrrr_sptmpl"]]
)
