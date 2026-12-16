################################################################################
# Calculate annual NEI covariates for scheduled AQS sites and years.

################################################################################
# Load libraries.
library(amadeus)

################################################################################
# Import configured inputs and map observation years to inventory years.
chr_config_dir <- snakemake@params[["chr_config_dir"]]
list_train_feat_schedule_annual_tmpl <- qs2::qs_read(
  snakemake@input[["list_train_feat_schedule_annual_tmpl"]]
)
int_task_years <- as.integer(vapply(
  list_train_feat_schedule_annual_tmpl,
  function(list_task) list_task$years,
  numeric(1L)
))
# process_nei() currently supports the 2017 and 2020 inventories.
if (any(!int_task_years %in% 2017:2022)) {
  stop(
    "Update NEI processing and inventory mapping for years outside 2017-2022."
  )
}
int_nei_years <- ifelse(int_task_years < 2020L, 2017L, 2020L)
chr_task_parquet <- vapply(
  list_train_feat_schedule_annual_tmpl,
  function(list_task) {
    file.path(
      beethoven::task_directory("nei", list_task),
      sprintf("nei_%d0101_%d1231.parquet", list_task$years, list_task$years)
    )
  },
  character(1L)
)
lgl_missing <- !file.exists(chr_task_parquet)

################################################################################
# Read each required inventory once; completed tasks need no source reads.
list_nei_inventory <- list()
if (any(lgl_missing)) {
  options(tigris_use_cache = TRUE)
  sf_nei_counties_sp <- tigris::counties(year = 2020, cb = FALSE)
  for (int_inventory_year in unique(int_nei_years[lgl_missing])) {
    list_nei_inventory[[as.character(int_inventory_year)]] <-
      amadeus::process_nei(
        path = file.path(chr_config_dir, "nei", "data_files"),
        county = sf_nei_counties_sp,
        year = int_inventory_year
      )
  }
}

################################################################################
# Calculate county covariates only for the sites in each scheduled task.
for (int_i in seq_along(list_train_feat_schedule_annual_tmpl)) {
  list_task <- list_train_feat_schedule_annual_tmpl[[int_i]]
  chr_completed <- beethoven::task_read("nei", list_task)
  if (!is.null(chr_completed)) {
    message("Skipping completed NEI year: ", list_task$years)
    next
  }
  chr_parquet <- chr_task_parquet[int_i]
  dir.create(dirname(chr_parquet), recursive = TRUE, showWarnings = FALSE)
  if (lgl_missing[int_i]) {
    message("Calculating NEI year: ", list_task$years)
    dt_nei <- amadeus::calculate_nei(
      from = list_nei_inventory[[as.character(int_nei_years[int_i])]],
      locs = list_task$sites[, "site_id"],
      locs_id = "site_id",
      geom = FALSE
    ) |>
      dplyr::select(site_id, TRF_NEINP_0_00000) |>
      data.table::as.data.table()
    # Retain sites without a matched inventory as missing, not zero.
    dt_nei <- merge(
      data.table::data.table(site_id = list_task$sites$site_id),
      dt_nei,
      by = "site_id",
      all.x = TRUE,
      sort = FALSE
    )
    stopifnot(anyDuplicated(dt_nei$site_id) == 0L)
    dt_nei$year <- as.integer(list_task$years)
    data.table::setcolorder(dt_nei, c("site_id", "year", "TRF_NEINP_0_00000"))
    arrow::write_parquet(dt_nei, chr_parquet)
  }
  beethoven::task_save("nei", list_task, chr_parquet)
}

################################################################################
# Save the cumulative annual manifest, including when the schedule is empty.
db_train_feat_nei_sptmpl <- beethoven::source_manifest("nei")
qs2::qs_save(
  db_train_feat_nei_sptmpl,
  snakemake@output[["db_train_feat_nei_sptmpl"]]
)
