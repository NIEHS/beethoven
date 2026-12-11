################################################################################
# Derive hourly batches and boundaries from the initialized calendar dates.

################################################################################
# Load libraries and source local functions.
library(amadeus)

################################################################################
# Import configured variables and inputs.
chr_init_dates <- qs2::qs_read(snakemake@input[["chr_init_dates"]])
int_config_batch240 <- snakemake@params[["int_config_batch240"]]
int_config_batch24 <- snakemake@params[["int_config_batch24"]]

################################################################################
#                                   FEATURES                                   #
################################################################################
# Expand all date and hour combinations to full temporal sequence.
df_feat_index_tmpl <- expand.grid(
  date = chr_init_dates,
  hour = amadeus:::sequence_times(colon = TRUE)
)
chr_feat_index_tmpl <- sort(
  sprintf("%s %s:00", df_feat_index_tmpl$date, df_feat_index_tmpl$hour)
)

################################################################################
# Batch temporal sequence based on batch-hour size.
list_feat_index_tmpl <- split(
  chr_feat_index_tmpl,
  ceiling(seq_along(chr_feat_index_tmpl) / int_config_batch240)
)

################################################################################
# Batch boundaries: inclusive start and exclusive end, in UTC.
list_feat_stamp_tmpl <- lapply(
  list_feat_index_tmpl,
  function(x) {
    time_bounds <- as.POSIXct(
      beethoven::fl_dates(x),
      format = "%Y-%m-%d %H:%M:%S",
      tz = "UTC"
    )

    # Advance the last included hour to the exclusive end boundary.
    time_bounds[2] <- time_bounds[2] + 3600

    stats::setNames(
      format(time_bounds, "%Y%m%d%H%M", tz = "UTC"),
      c("start", "end")
    )
  }
)

################################################################################
# Name batches using their inclusive start and exclusive end stamps.
chr_feat_stamp_tmpl <- vapply(
  list_feat_stamp_tmpl,
  function(x) {
    paste(x[["start"]], x[["end"]], sep = "_")
  },
  FUN.VALUE = character(1)
)

################################################################################
#                                     GRID                                     #
################################################################################
# Expand all date and hour combinations to full temporal sequence.
df_grid_index_tmpl <- expand.grid(
  date = chr_init_dates,
  hour = amadeus:::sequence_times(colon = TRUE)
)
chr_grid_index_tmpl <- sort(
  sprintf("%s %s:00", df_grid_index_tmpl$date, df_grid_index_tmpl$hour)
)

################################################################################
# Batch temporal sequence based on batch-hour size.
list_grid_index_tmpl <- split(
  chr_grid_index_tmpl,
  ceiling(seq_along(chr_grid_index_tmpl) / int_config_batch24)
)

################################################################################
# Batch boundaries: inclusive start and exclusive end, in UTC.
list_grid_stamp_tmpl <- lapply(
  list_grid_index_tmpl,
  function(x) {
    time_bounds <- as.POSIXct(
      beethoven::fl_dates(x),
      format = "%Y-%m-%d %H:%M:%S",
      tz = "UTC"
    )

    # Advance the last included hour to the exclusive end boundary.
    time_bounds[2] <- time_bounds[2] + 3600

    stats::setNames(
      format(time_bounds, "%Y%m%d%H%M", tz = "UTC"),
      c("start", "end")
    )
  }
)

################################################################################
# Name batches using their inclusive start and exclusive end stamps.
chr_grid_stamp_tmpl <- vapply(
  list_grid_stamp_tmpl,
  function(x) {
    paste(x[["start"]], x[["end"]], sep = "_")
  },
  FUN.VALUE = character(1)
)

################################################################################
# Feature batches
qs2::qs_save(chr_feat_index_tmpl, snakemake@output[["chr_feat_index_tmpl"]])
qs2::qs_save(list_feat_index_tmpl, snakemake@output[["list_feat_index_tmpl"]])
qs2::qs_save(list_feat_stamp_tmpl, snakemake@output[["list_feat_stamp_tmpl"]])
qs2::qs_save(chr_feat_stamp_tmpl, snakemake@output[["chr_feat_stamp_tmpl"]])
# Grid batches
qs2::qs_save(chr_grid_index_tmpl, snakemake@output[["chr_grid_index_tmpl"]])
qs2::qs_save(list_grid_index_tmpl, snakemake@output[["list_grid_index_tmpl"]])
qs2::qs_save(list_grid_stamp_tmpl, snakemake@output[["list_grid_stamp_tmpl"]])
qs2::qs_save(chr_grid_stamp_tmpl, snakemake@output[["chr_grid_stamp_tmpl"]])
