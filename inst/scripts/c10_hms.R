################################################################################
# Calculate HMS covariates at unique AQS locations (spatial only).

################################################################################
# Load libraries and source local functions.
library(amadeusdb)

################################################################################
# Import configured variables and inputs.
chr_config_dir <- snakemake@params[["chr_config_dir"]]
list_feat_index_tmpl <- qs2::qs_read(snakemake@input[["list_feat_index_tmpl"]])
chr_feat_stamp_tmpl <- qs2::qs_read(snakemake@input[["chr_feat_stamp_tmpl"]])
sf_train_sites_sp <- qs2::qs_read(snakemake@input[["sf_train_sites_sp"]])

################################################################################
# Dynamic load of GDAL library to be used by SedonaDB.
dyn.load(
  file.path(Sys.getenv("HOME"), ".conda/envs/beethoven/lib/libgdal.so.39"),
  local = FALSE,
  now = TRUE
)

################################################################################
# Calculate daily HMS covariates within each initialized time batch.
list_train_feat_hms_sptmpl <- lapply(
  seq_along(list_feat_index_tmpl),
  function(i) {
    chr_batch_dates <- unique(substr(list_feat_index_tmpl[[i]], 1L, 10L))
    message("Processing HMS batch ", i, "/", length(list_feat_index_tmpl))
    amadeusdb::sedona_hms(
      date = as.character(beethoven::fl_dates(chr_batch_dates)),
      input = file.path(chr_config_dir, "hms", "data_files"),
      output = "output/train/feat/hms/",
      locs = sf_train_sites_sp,
      locs_id = "site_id",
      radius = 0,
      batch = length(chr_batch_dates)
    )
  }
)
names(list_train_feat_hms_sptmpl) <- chr_feat_stamp_tmpl

################################################################################
qs2::qs_save(
  list_train_feat_hms_sptmpl,
  snakemake@output[["db_train_feat_hms_sptmpl"]]
)
