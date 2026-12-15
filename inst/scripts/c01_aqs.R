################################################################################
# Process AQS locations as {sf} and {data.table}.

################################################################################
# Load libraries and source local functions.
library(amadeus)

################################################################################
# Import configured variables and inputs.
chr_config_dir <- snakemake@params[["chr_config_dir"]]
chr_init_dates <- qs2::qs_read(snakemake@input[["chr_init_dates"]])
int_init_years <- qs2::qs_read(snakemake@input[["int_init_years"]])
list_feat_index_tmpl <- qs2::qs_read(snakemake@input[["list_feat_index_tmpl"]])
list_feat_stamp_tmpl <- qs2::qs_read(snakemake@input[["list_feat_stamp_tmpl"]])
chr_feat_stamp_tmpl <- qs2::qs_read(snakemake@input[["chr_feat_stamp_tmpl"]])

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
# Import EPA Methods for Criteria Pollutants and Qualifiers CSVs.
chr_aqs_codetables_base <- "https://aqs.epa.gov/aqsweb/documents/codetables/"
chr_train_aqs_methods <- file.path(
  chr_config_dir,
  "aqs",
  "df_train_aqs_criteria.csv"
)
if (!file.exists(chr_train_aqs_methods)) {
  download.file(
    paste0(chr_aqs_codetables_base, "methods_criteria.csv"),
    chr_train_aqs_methods
  )
}
df_train_aqs_methods <- read.csv(chr_train_aqs_methods)
chr_train_aqs_qualifiers <- file.path(
  chr_config_dir,
  "aqs",
  "df_train_aqs_qualifiers.csv"
)
if (!file.exists(chr_train_aqs_qualifiers)) {
  download.file(
    paste0(chr_aqs_codetables_base, "qualifiers.csv"),
    chr_train_aqs_qualifiers
  )
}
df_train_aqs_qualifiers <- read.csv(chr_train_aqs_qualifiers)

################################################################################
# Minimum and maximum values for measurements according to method code.
df_train_aqs_methodminmax <- df_train_aqs_methods |>
  dplyr::filter(
    Parameter.Code == 88101,
    Recording.Mode == "Continuous"
  ) |>
  dplyr::transmute(
    method = as.integer(Method.Code),
    min = as.numeric(Min.Value),
    max = as.numeric(Max.Value)
  ) |>
  dplyr::distinct(method, .keep_all = TRUE)

################################################################################
# Decode the qualifier shown in the hourly file.
df_train_aqs_qualifierlookup <- df_train_aqs_qualifiers |>
  dplyr::transmute(
    qualifier = trimws(as.character(Qualifier.Code)),
    qualifier_type = Qualifier.Type
  ) |>
  dplyr::distinct(qualifier, .keep_all = TRUE)

################################################################################
# Import spatiotemporal AQS monitoring locations with monitored data values
# across defined time period.
dt_train_raw_aqs_sptmpl <- amadeus::process_aqs(
  path = file.path(chr_config_dir, "aqs", "data_files"),
  date = beethoven::fl_dates(chr_init_dates),
  mode = "available-data",
  data_field = "Sample.Measurement",
  resolution_temporal = "hourly",
  return_format = "data.table",
  tz = "gmt"
)
dt_train_raw_aqs_sptmpl[,
  time := as.POSIXct(
    time,
    format = "%Y-%m-%d %H:%M",
    tz = "UTC"
  )
]

################################################################################
# AQS observations quality control and filtering.
df_train_qc_aqs_sptmpl <- dt_train_raw_aqs_sptmpl |>
  dplyr::mutate(
    method = as.integer(Method.Code),
    qualifier = dplyr::na_if(
      trimws(as.character(Qualifier)),
      ""
    )
  ) |>
  dplyr::left_join(df_train_aqs_methodminmax, by = "method") |>
  dplyr::left_join(df_train_aqs_qualifierlookup, by = "qualifier") |>
  dplyr::mutate(
    qc_reason = dplyr::case_when(
      # ------------------------------------------------------------------------
      # Missing site, time, or POC identifier.
      is.na(site_id) | is.na(time) | is.na(POC) ~ "missing_identity",
      # ------------------------------------------------------------------------
      # Missing or infinite observation value.
      is.na(Sample.Measurement) |
        !is.finite(Sample.Measurement) ~ "missing_measurement",
      # ------------------------------------------------------------------------
      # Missing or non ug/m3 units.
      is.na(Units.of.Measure) |
        Units.of.Measure != "Micrograms/cubic meter (LC)" ~ "unexpected_units",
      # ------------------------------------------------------------------------
      # Missing method type or a method other than FRM/FEM.
      is.na(Method.Type) |
        !(Method.Type %in% c("FRM", "FEM")) ~ "other_method_type",
      # ------------------------------------------------------------------------
      # Unknown measurement limits.
      is.na(min) | is.na(max) ~ "unknown_method_limits",
      # ------------------------------------------------------------------------
      # Above maximum or below minimum for method range.
      Sample.Measurement < min |
        Sample.Measurement > max ~ "outside_method_range",
      # ------------------------------------------------------------------------
      # Nonblank qualifier absent from the EPA lookup table.
      !is.na(qualifier) & is.na(qualifier_type) ~ "unknown_qualifier",
      # ------------------------------------------------------------------------
      # Null data qualifier.
      qualifier_type == "Null Data Qualifier" ~ "null_data_qualifier",
      # ------------------------------------------------------------------------
      # Review flag.
      qualifier_type == "Quality Assurance Qualifier" &
        !(qualifier %in% c("V", "1V", "VB")) ~
        "review_qa_qualifier",
      # ------------------------------------------------------------------------
      # Always keep if QC flags are not met.
      TRUE ~ "keep"
    ),
    qc_action = dplyr::case_when(
      qc_reason == "keep" ~ "keep",
      qc_reason %in%
        c(
          "unknown_method_limits",
          "unknown_qualifier",
          "review_qa_qualifier",
          "review_qualifier_type"
        ) ~ "review",
      TRUE ~ "exclude"
    )
  )

################################################################################
# Included only those observations marked "keep".
dt_train_obs_aqs_sptmpl <- df_train_qc_aqs_sptmpl |>
  dplyr::filter(qc_action == "keep") |>
  dplyr::select(site_id, lon, lat, time, Sample.Measurement)

################################################################################
# Retain QC-passing observations, including POC for monitor selection.
df_train_keep_aqs_sptmpl <- df_train_qc_aqs_sptmpl |>
  dplyr::filter(qc_action == "keep")

################################################################################
# Select one POC per site across the full configured study period.
# Prefer the most distinct QC-passing hours; break ties using the lowest POC.
# This maximizes retained hourly coverage but does not identify the EPA primary.
df_train_poc_aqs <- df_train_keep_aqs_sptmpl |>
  dplyr::group_by(site_id, POC) |>
  dplyr::summarise(
    n_hours = dplyr::n_distinct(time),
    .groups = "drop"
  ) |>
  dplyr::arrange(site_id, dplyr::desc(n_hours), POC) |>
  dplyr::distinct(site_id, .keep_all = TRUE)

################################################################################
# Retain QC-passing observations matching each site's selected POC.
# Hours available only from other POCs are discarded.
# Remove exact duplicates across the selected output columns.
dt_train_obs_aqs_sptmpl <- df_train_keep_aqs_sptmpl |>
  dplyr::semi_join(df_train_poc_aqs, by = c("site_id", "POC")) |>
  dplyr::select(site_id, lon, lat, time, Sample.Measurement) |>
  dplyr::distinct()

################################################################################
# Require one observation per site_id and UTC time after exact deduplication.
stopifnot(
  anyDuplicated(dt_train_obs_aqs_sptmpl, by = c("site_id", "time")) == 0L
)

################################################################################
# Unique AQS monitoring locations across defined time period.
# !!! Drops time and the monitored data values - location unique  !!!
# !!! identifiers and latitude/longitude coordinates only.        !!!
sf_train_sites_sp <- sf::st_as_sf(
  unique(dt_train_obs_aqs_sptmpl[, c("site_id", "lon", "lat")]),
  coords = c("lon", "lat"),
  crs = "EPSG:4326"
)
sf_train_sites_sp <- sf_train_sites_sp[
  order(sf_train_sites_sp$site_id),
  ,
  drop = FALSE
]
rownames(sf_train_sites_sp) <- NULL

################################################################################
# Read scheduling state if it exists; otherwise initialize version 0.
chr_train_feat_schedule_state_tmpl <- file.path(
  "output/train/schedule",
  "list_train_feat_schedule_state_tmpl.qs"
)
list_train_feat_schedule_state_tmpl <- if (
  file.exists(chr_train_feat_schedule_state_tmpl)
) {
  qs2::qs_read(chr_train_feat_schedule_state_tmpl)
} else {
  list(
    version = 0L,
    requested = NULL,
    completed = NULL
  )
}

################################################################################
# Assign a new output version when the requested sites or dates change.
# Repeating the same request retains its version for interrupted-run recovery.
list_train_feat_schedule_request_tmpl <- list(
  sites = sf_train_sites_sp,
  dates = sort(unique(chr_init_dates))
)
if (
  !identical(
    list_train_feat_schedule_request_tmpl,
    list_train_feat_schedule_state_tmpl$requested
  )
) {
  list_train_feat_schedule_state_tmpl$version <-
    list_train_feat_schedule_state_tmpl$version + 1L
  list_train_feat_schedule_state_tmpl$requested <-
    list_train_feat_schedule_request_tmpl
}
chr_train_feat_version <- paste0(
  "v",
  list_train_feat_schedule_state_tmpl$version
)

################################################################################
# Identify sites and periods absent from the completed request.
# Existing site locations and calculation settings are assumed unchanged.
chr_completed_sites <- if (
  is.null(list_train_feat_schedule_state_tmpl$completed)
) {
  character()
} else {
  list_train_feat_schedule_state_tmpl$completed$sites$site_id
}
chr_completed_dates <- if (
  is.null(list_train_feat_schedule_state_tmpl$completed)
) {
  character()
} else {
  list_train_feat_schedule_state_tmpl$completed$dates
}
sf_added_sites_sp <- sf_train_sites_sp[
  !sf_train_sites_sp$site_id %in% chr_completed_sites,
  ,
  drop = FALSE
]
int_completed_years <- unique(as.integer(
  substr(chr_completed_dates, 1L, 4L)
))

################################################################################
# Schedule added sites for previous dates and all sites for added dates.
# Preserve hourly timestamps so GEOS, HRRR, and HMS can share this profile.
list_train_feat_schedule_daily_tmpl <- list()
for (int_i in seq_along(list_feat_index_tmpl)) {
  chr_times <- list_feat_index_tmpl[[int_i]]
  lgl_previous <- substr(chr_times, 1L, 10L) %in% chr_completed_dates
  list_task_dates <- list(
    previous = chr_times[lgl_previous],
    added = chr_times[!lgl_previous]
  )
  for (chr_group in names(list_task_dates)) {
    sf_task_sites_sp <- if (chr_group == "previous") {
      sf_added_sites_sp
    } else {
      sf_train_sites_sp
    }
    chr_task_dates <- list_task_dates[[chr_group]]
    if (!nrow(sf_task_sites_sp) || !length(chr_task_dates)) {
      next
    }
    int_task <- length(list_train_feat_schedule_daily_tmpl) + 1L
    list_train_feat_schedule_daily_tmpl[[int_task]] <- list(
      dates = chr_task_dates,
      sites = sf_task_sites_sp,
      version = chr_train_feat_version
    )
    names(list_train_feat_schedule_daily_tmpl)[int_task] <-
      chr_feat_stamp_tmpl[int_i]
  }
}

################################################################################
# Schedule added sites for existing years and all sites for added years.
list_train_feat_schedule_annual_tmpl <- list()
for (int_year in int_init_years) {
  sf_task_sites_sp <- if (int_year %in% int_completed_years) {
    sf_added_sites_sp
  } else {
    sf_train_sites_sp
  }
  if (!nrow(sf_task_sites_sp)) {
    next
  }
  list_train_feat_schedule_annual_tmpl[[as.character(int_year)]] <- list(
    years = int_year,
    sites = sf_task_sites_sp,
    version = chr_train_feat_version
  )
}

################################################################################
# Separate AQS observations across initialized time batches.
list_train_obs_aqs_sptmpl <- lapply(
  seq_along(list_feat_stamp_tmpl),
  function(int_i) {
    chr_parquet <- file.path(
      "output/train/feat/aqs",
      paste0("aqs_", chr_feat_stamp_tmpl[int_i], ".parquet")
    )
    time_bounds <- as.POSIXct(
      list_feat_stamp_tmpl[[int_i]][c("start", "end")],
      format = "%Y%m%d%H%M",
      tz = "UTC"
    )
    message("Writing AQS batch: ", chr_feat_stamp_tmpl[int_i])
    arrow::write_parquet(
      dt_train_obs_aqs_sptmpl[
        time >= time_bounds[1] & time < time_bounds[2]
      ],
      chr_parquet
    )
    chr_parquet
  }
)
names(list_train_obs_aqs_sptmpl) <- chr_feat_stamp_tmpl

################################################################################
qs2::qs_save(sf_train_sites_sp, snakemake@output[["sf_train_sites_sp"]])
qs2::qs_save(
  list_train_obs_aqs_sptmpl,
  snakemake@output[["db_train_obs_aqs_sptmpl"]]
)
qs2::qs_save(
  list_train_feat_schedule_daily_tmpl,
  snakemake@output[["list_train_feat_schedule_daily_tmpl"]]
)
qs2::qs_save(
  list_train_feat_schedule_annual_tmpl,
  snakemake@output[["list_train_feat_schedule_annual_tmpl"]]
)
# Persist the request and version without marking scheduled work completed.
qs2::qs_save(
  list_train_feat_schedule_state_tmpl,
  chr_train_feat_schedule_state_tmpl
)
