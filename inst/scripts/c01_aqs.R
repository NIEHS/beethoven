################################################################################
# Process AQS locations as {sf} and {data.table}.

################################################################################
# Load libraries and source local functions.
library(amadeus)
source("R/process.R")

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
dt_train_raw_aqs_sptmpl <- process_aqs2(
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

################################################################################
# Separate AQS observations across initialized time batches.
# Existing batches are reused; regenerate them after changing QC or POC filters.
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
