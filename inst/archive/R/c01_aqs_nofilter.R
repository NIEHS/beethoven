################################################################################
# Process AQS locations as {sf} and {data.table}.

################################################################################
# Load libraries and source local functions.
library(amadeus)

################################################################################
# Import configured variables and inputs.
chr_config_dir <- snakemake@params[["chr_config_dir"]]
chr_init_dates <- qs2::qs_read(snakemake@input[["chr_init_dates"]])
list_init_stamp_tmpl <- qs2::qs_read(snakemake@input[["list_init_stamp_tmpl"]])
chr_init_stamp_tmpl <- qs2::qs_read(snakemake@input[["chr_init_stamp_tmpl"]])

################################################################################
# Import download lists.
list_dl_collect <- list(
  aqs = qs2::qs_read(snakemake@input[["list_dl_aqs"]]),
  geos = qs2::qs_read(snakemake@input[["list_dl_geos"]]),
  hrrr = qs2::qs_read(snakemake@input[["list_dl_hrrr"]]),
  hms = qs2::qs_read(snakemake@input[["list_dl_hms"]]),
  gmted = qs2::qs_read(snakemake@input[["list_dl_gmted"]]),
  koppengeiger = qs2::qs_read(snakemake@input[["list_dl_koppengeiger"]]),
  ecoregions = qs2::qs_read(snakemake@input[["list_dl_ecoregions"]]),
  groads = qs2::qs_read(snakemake@input[["list_dl_groads"]]),
  population = qs2::qs_read(snakemake@input[["list_dl_population"]])
)

################################################################################
# Import unique AQS monitoring locations across defined time period.
# !!! Does not import the monitored data values - location unique !!!
# !!! identifiers and latitude/longitude coordinates only.        !!!
sf_train_sites_sp <- amadeus::process_aqs(
  path = file.path(chr_config_dir, "aqs", "data_files"),
  date = beethoven::fl_dates(chr_init_dates),
  mode = "location",
  data_field = "Sample.Measurement",
  resolution_temporal = "hourly",
  return_format = "sf",
  tz = "gmt"
)

################################################################################
# Import spatiotemporal AQS monitoring locations with monitored data values
# across defined time period.
dt_train_obs_aqs_sptmpl <- amadeus::process_aqs(
  path = file.path(chr_config_dir, "aqs", "data_files"),
  date = beethoven::fl_dates(chr_init_dates),
  mode = "available-data",
  data_field = "Sample.Measurement",
  resolution_temporal = "hourly",
  return_format = "data.table",
  tz = "gmt"
)
dt_train_obs_aqs_sptmpl[,
  time := as.POSIXct(
    time,
    format = "%Y-%m-%d %H:%M",
    tz = "UTC"
  )
]

################################################################################
# Separate AQS observations across initialized time batches.
list_train_obs_aqs_sptmpl <- lapply(
  seq_along(list_init_stamp_tmpl),
  function(i) {
    chr_parquet <- file.path(
      "output/train/feat/aqs",
      paste0("aqs_", chr_init_stamp_tmpl[i], ".parquet")
    )
    if (file.exists(chr_parquet)) {
      message("Skipping AQS batch: ", chr_init_stamp_tmpl[i])
    } else {
      message(
        "Calculating AQS batch ",
        i,
        "/",
        length(list_init_stamp_tmpl)
      )
      time_bounds <- as.POSIXct(
        list_init_stamp_tmpl[[i]][c("start", "end")],
        format = "%Y%m%d%H%M",
        tz = "UTC"
      )
      arrow::write_parquet(
        dt_train_obs_aqs_sptmpl[time >= time_bounds[1] & time < time_bounds[2]],
        chr_parquet
      )
    }
    chr_parquet
  }
)
names(list_train_obs_aqs_sptmpl) <- chr_init_stamp_tmpl

################################################################################
qs2::qs_save(sf_train_sites_sp, snakemake@output[["sf_train_sites_sp"]])
qs2::qs_save(
  list_train_obs_aqs_sptmpl,
  snakemake@output[["db_train_obs_aqs_sptmpl"]]
)
