################################################################################
# Calculate HMS covariates for scheduled AQS sites and dates.

################################################################################
# Load libraries and source local functions.
library(amadeusdb)

################################################################################
# Import configured variables and inputs.
chr_config_dir <- snakemake@params[["chr_config_dir"]]
list_train_feat_schedule_daily_tmpl <- qs2::qs_read(
  snakemake@input[["list_train_feat_schedule_daily_tmpl"]]
)
chr_feat_stamp_tmpl <- qs2::qs_read(snakemake@input[["chr_feat_stamp_tmpl"]])

################################################################################
# Dynamic load of GDAL library to be used by SedonaDB.
dyn.load(
  file.path(Sys.getenv("HOME"), ".conda/envs/beethoven/lib/libgdal.so.39"),
  local = FALSE,
  now = TRUE
)

################################################################################
# Calculate daily HMS covariates within each scheduled task.
list_train_feat_hms_sptmpl <- lapply(
  seq_along(list_train_feat_schedule_daily_tmpl),
  function(int_i) {
    list_task <- list_train_feat_schedule_daily_tmpl[[int_i]]
    chr_completed <- beethoven::task_read("hms", list_task)
    if (!is.null(chr_completed)) {
      message("Skipping completed HMS task: ", int_i)
      return(chr_completed)
    }
    chr_directory <- beethoven::task_directory("hms", list_task)
    dir.create(chr_directory, recursive = TRUE, showWarnings = FALSE)
    chr_batch_dates <- unique(substr(list_task$dates, 1L, 10L))
    message(
      "Processing HMS task ",
      int_i,
      "/",
      length(list_train_feat_schedule_daily_tmpl)
    )
    chr_parquet <- file.path(
      chr_directory,
      sprintf(
        "hms_%s_%s.parquet",
        gsub("-", "", min(chr_batch_dates)),
        gsub("-", "", max(chr_batch_dates))
      )
    )
    if (!file.exists(chr_parquet)) {
      chr_parquet <- amadeusdb::sedona_hms(
        date = as.character(beethoven::fl_dates(chr_batch_dates)),
        input = file.path(chr_config_dir, "hms", "data_files"),
        output = chr_directory,
        locs = list_task$sites,
        locs_id = "site_id",
        radius = 0,
        batch = length(chr_batch_dates)
      )
    }
    # Existing raw caches may contain sites outside this task's request.
    sedonadb::sd_to_view(
      sedonadb::sd_read_parquet(chr_parquet),
      "db_hms_task",
      overwrite = TRUE
    )
    sedonadb::sd_to_view(
      sedonadb::as_sedonadb_dataframe(
        data.frame(site_id = list_task$sites$site_id)
      ),
      "db_hms_task_sites",
      overwrite = TRUE
    )
    on.exit(
      amadeusdb::cleanup_views(c("db_hms_task", "db_hms_task_sites")),
      add = TRUE
    )
    chr_joined <- amadeusdb::join_write(
      output = file.path(chr_directory, "join"),
      merge = paste(
        "SELECT h.* FROM db_hms_task h INNER JOIN db_hms_task_sites s",
        "ON h.site_id = s.site_id"
      )
    )
    beethoven::task_save("hms", list_task, chr_joined)
    chr_joined
  }
)

################################################################################
list_train_feat_hms_sptmpl <- beethoven::source_manifest(
  "hms",
  chr_feat_stamp_tmpl
)
qs2::qs_save(
  list_train_feat_hms_sptmpl,
  snakemake@output[["db_train_feat_hms_sptmpl"]]
)
