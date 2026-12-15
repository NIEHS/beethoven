################################################################################
# Calculate annual NEI covariates at unique AQS locations using county totals.

################################################################################
# Load libraries and source local functions.
library(amadeus)

################################################################################
# Import configured variables and inputs.
chr_config_dir <- snakemake@params[["chr_config_dir"]]
int_init_years <- qs2::qs_read(snakemake@input[["int_init_years"]])
sf_train_sites_sp <- qs2::qs_read(snakemake@input[["sf_train_sites_sp"]])

################################################################################
# Carry the latest prior inventory forward to each observation year.
# process_nei() currently supports 2017 and 2020 inventories only.
if (any(!int_init_years %in% 2017:2022)) {
  stop(
    "Update NEI processing and inventory mapping for years outside 2017-2022."
  )
}
int_nei_years <- ifelse(int_init_years < 2020L, 2017L, 2020L)
db_train_feat_nei_sptmpl <- file.path(
  "output/train/feat/nei",
  sprintf("nei_%d0101_%d1231.parquet", int_init_years, int_init_years)
)
bin_nei_missing <- !file.exists(db_train_feat_nei_sptmpl)
dir.create("output/train/feat/nei", recursive = TRUE, showWarnings = FALSE)

################################################################################
# Load county boundaries only when an annual output needs calculating.
if (any(bin_nei_missing)) {
  options(tigris_use_cache = TRUE)
  sf_nei_counties_sp <- tigris::counties(year = 2020, cb = FALSE)
}

################################################################################
# Calculate each inventory once, then write the corresponding study years.
# Rebuild cached files when the sites or source inventories change.
for (y in unique(int_nei_years)) {
  int_nei_index <- which(int_nei_years == y & bin_nei_missing)
  if (length(int_nei_index) == 0L) {
    message("Skipping NEI calculation for inventory: ", y)
    next
  }

  message("Performing NEI calculation for inventory: ", y)
  dt_nei <- amadeus::calculate_nei(
    from = amadeus::process_nei(
      path = file.path(chr_config_dir, "nei", "data_files"),
      county = sf_nei_counties_sp,
      year = y
    ),
    locs = sf_train_sites_sp[, "site_id"],
    locs_id = "site_id",
    geom = FALSE
  ) |>
    dplyr::select(site_id, TRF_NEINP_0_00000) |>
    data.table::as.data.table()

  # Retain sites without a matched county inventory as missing, not zero.
  dt_nei <- merge(
    data.table::data.table(site_id = sf_train_sites_sp$site_id),
    dt_nei,
    by = "site_id",
    all.x = TRUE,
    sort = FALSE
  )
  stopifnot(anyDuplicated(dt_nei$site_id) == 0L)
  for (i in int_nei_index) {
    dt_nei$year <- as.integer(int_init_years[i])
    data.table::setcolorder(dt_nei, c("site_id", "year", "TRF_NEINP_0_00000"))
    arrow::write_parquet(dt_nei, db_train_feat_nei_sptmpl[i])
  }
}

################################################################################
# Save the annual Parquet paths as the QS manifest consumed by c99_merge.
qs2::qs_save(
  db_train_feat_nei_sptmpl,
  snakemake@output[["db_train_feat_nei_sptmpl"]]
)
