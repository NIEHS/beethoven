################################################################################
# Derive hourly batches and boundaries from the initialized calendar dates.

################################################################################
# Load libraries and source local functions.
library(amadeus)

################################################################################
# Import configured variables and inputs.
chr_init_dates <- qs2::qs_read(snakemake@input[["chr_init_dates"]])
int_config_batchhours <- snakemake@params[["int_config_batchhours"]]

################################################################################
# Expand all date and hour combinations to full temporal sequence.
df_init_index_tmpl <- expand.grid(
  date = chr_init_dates,
  hour = amadeus:::sequence_times(colon = TRUE)
)
chr_init_index_tmpl <- sort(
  sprintf("%s %s:00", df_init_index_tmpl$date, df_init_index_tmpl$hour)
)

################################################################################
# Batch temporal sequence based on batch-hour size.
list_init_index_tmpl <- split(
  chr_init_index_tmpl,
  ceiling(seq_along(chr_init_index_tmpl) / int_config_batchhours)
)

################################################################################
# Batch boundaries: inclusive start and exclusive end, in UTC.
list_init_stamp_tmpl <- lapply(
  list_init_index_tmpl,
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
chr_init_stamp_tmpl <- vapply(
  list_init_stamp_tmpl,
  function(x) {
    paste(x[["start"]], x[["end"]], sep = "_")
  },
  FUN.VALUE = character(1)
)

################################################################################
qs2::qs_save(chr_init_index_tmpl, snakemake@output[["chr_init_index_tmpl"]])
qs2::qs_save(list_init_index_tmpl, snakemake@output[["list_init_index_tmpl"]])
qs2::qs_save(list_init_stamp_tmpl, snakemake@output[["list_init_stamp_tmpl"]])
qs2::qs_save(chr_init_stamp_tmpl, snakemake@output[["chr_init_stamp_tmpl"]])
