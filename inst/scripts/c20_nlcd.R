################################################################################
# Calculate annual NLCD covariates for scheduled AQS sites and years.

################################################################################
# Load libraries.
library(amadeus)

################################################################################
# Import configured variables and the annual schedule.
chr_config_dir <- snakemake@params[["chr_config_dir"]]
int_config_radii <- snakemake@params[["int_config_radii"]]
list_train_feat_schedule_annual_tmpl <- qs2::qs_read(
  snakemake@input[["list_train_feat_schedule_annual_tmpl"]]
)

################################################################################
# Reuse completed tasks or calculate all radii for the scheduled sites.
list_train_feat_nlcd_annual <- lapply(
  list_train_feat_schedule_annual_tmpl,
  function(list_task) {
    chr_completed <- beethoven::task_read("nlcd", list_task)
    if (!is.null(chr_completed)) {
      message("Skipping completed NLCD year: ", list_task$years)
      return(chr_completed)
    }
    int_year <- as.integer(list_task$years)
    chr_directory <- beethoven::task_directory("nlcd", list_task)
    dir.create(chr_directory, recursive = TRUE, showWarnings = FALSE)
    chr_parquet <- file.path(
      chr_directory,
      sprintf("nlcd_%d0101_%d1231.parquet", int_year, int_year)
    )
    if (!file.exists(chr_parquet)) {
      message("Calculating NLCD year: ", int_year)
      rast_nlcd <- amadeus::process_nlcd(
        path = file.path(chr_config_dir, "nlcd"),
        year = int_year
      )
      list_train_feat_nlcd_radii <- lapply(
        int_config_radii,
        function(int_radius) {
          amadeus::calculate_nlcd(
            from = rast_nlcd,
            locs = list_task$sites,
            locs_id = "site_id",
            geom = FALSE,
            radius = int_radius
          )
        }
      )
      dt_nlcd <- beethoven::reduce_merge(
        list_in = list_train_feat_nlcd_radii,
        by = c("site_id", "time"),
        all.x = TRUE,
        all.y = TRUE
      )
      data.table::setnames(dt_nlcd, "time", "year")
      arrow::write_parquet(dt_nlcd, chr_parquet)
    }
    beethoven::task_save("nlcd", list_task, chr_parquet)
    chr_parquet
  }
)

################################################################################
# Keep the same land-cover columns across completed years and output versions.
db_train_feat_nlcd_sptmpl <- beethoven::source_manifest("nlcd")
list_train_feat_nlcd_annual <- lapply(
  db_train_feat_nlcd_sptmpl,
  function(chr_parquet) {
    data.table::as.data.table(arrow::read_parquet(chr_parquet))
  }
)
chr_nlcd_columns <- unique(unlist(
  lapply(list_train_feat_nlcd_annual, names),
  use.names = FALSE
))
for (int_i in seq_along(list_train_feat_nlcd_annual)) {
  dt_nlcd <- list_train_feat_nlcd_annual[[int_i]]
  if (identical(names(dt_nlcd), chr_nlcd_columns)) {
    next
  }
  # Fill absent classes without replacing existing missing values.
  for (chr_column in setdiff(chr_nlcd_columns, names(dt_nlcd))) {
    dt_nlcd[[chr_column]] <- 0
  }
  data.table::setcolorder(dt_nlcd, chr_nlcd_columns)
  arrow::write_parquet(dt_nlcd, db_train_feat_nlcd_sptmpl[int_i])
}

################################################################################
# Save the cumulative annual manifest, including when the schedule is empty.
qs2::qs_save(
  db_train_feat_nlcd_sptmpl,
  snakemake@output[["db_train_feat_nlcd_sptmpl"]]
)
