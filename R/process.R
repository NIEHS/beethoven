process_aqs2 <- function(
  path = NULL,
  date = c("2018-01-01", "2022-12-31"),
  mode = c("date-location", "available-data", "location"),
  data_field = "Arithmetic.Mean",
  return_format = c("terra", "sf", "data.table"),
  extent = NULL,
  resolution_temporal = c("daily", "hourly"),
  tz = c("local", "gmt"),
  ...
) {
  # ----------------------------------------------------------------------------
  # Check arguments.
  mode <- match.arg(mode)
  return_format <- match.arg(return_format)
  resolution_temporal <- match.arg(resolution_temporal)
  tz <- match.arg(tz)
  # ----------------------------------------------------------------------------
  # Fill data field if missing.
  if (missing(data_field)) {
    data_field <- if (resolution_temporal == "hourly") {
      "Sample.Measurement"
    } else {
      "Arithmetic.Mean"
    }
  }
  # ----------------------------------------------------------------------------
  # Date column based on time zone selection.
  date_tz <- ifelse(tz == "local", "Date.Local", "Date.GMT")
  if (resolution_temporal == "daily" && tz == "gmt") {
    message(
      "GMT time zone not applicable for daily data; using `Date.Local`."
    )
    date_tz <- "Date.Local"
  }
  time_tz <- ifelse(tz == "local", "Time.Local", "Time.GMT")
  # ----------------------------------------------------------------------------
  # Read files from path if path is a directory.
  if (length(path) == 1 && dir.exists(path)) {
    path <- list.files(
      path = path,
      pattern = "*.csv$",
      full.names = TRUE
    )
  }
  stopifnot(length(path) > 0)
  # ----------------------------------------------------------------------------
  # Read all CSV files.
  list_readcsv <- lapply(path, read.csv)
  # ----------------------------------------------------------------------------
  # Bind data.frames to single data.table.
  dt_sites <- data.table::rbindlist(list_readcsv, fill = TRUE)
  # ----------------------------------------------------------------------------
  # Define unique site identifiers.
  dt_sites$site_id <- sprintf(
    "%02d%03d%04d%05d",
    as.integer(dt_sites$State.Code),
    as.integer(dt_sites$County.Code),
    as.integer(dt_sites$Site.Num),
    as.integer(dt_sites$Parameter.Code)
  )
  # ----------------------------------------------------------------------------
  # Clean/prepare dates and times.
  date_sequence <- as.Date(amadeus:::sequence_dates(date, hyphen = TRUE))
  time_sequence <- sprintf("%02d:00", 0:23)
  # ----------------------------------------------------------------------------
  # Parse dates and times.
  date_parse <- as.Date(rep(NA_character_, nrow(dt_sites)))
  date_raw <- as.character(dt_sites[[date_tz]])
  idx_slash <- grepl("/", date_raw, fixed = TRUE)
  idx_dash <- grepl("-", date_raw, fixed = TRUE)
  date_parse[idx_slash] <- as.Date(date_raw[idx_slash], format = "%m/%d/%Y")
  date_parse[idx_dash] <- as.Date(date_raw[idx_dash], format = "%Y-%m-%d")
  dt_sites[[date_tz]] <- date_parse
  # ----------------------------------------------------------------------------
  # Keep 24 hour samples or ignore if hourly.
  duration_keep <- startsWith(as.character(dt_sites$Sample.Duration), "24")
  if (resolution_temporal == "hourly") {
    duration_keep <- rep(TRUE, nrow(dt_sites))
  } else if ("Observation.Count" %in% names(dt_sites)) {
    duration_keep <-
      duration_keep |
      (!is.na(dt_sites$Observation.Count) & dt_sites$Observation.Count == 24)
  }
  dt_sites$duration_keep <- duration_keep
  # ----------------------------------------------------------------------------
  # Time column.
  chr_time <- if (resolution_temporal == "daily") {
    as.character(dt_sites[[date_tz]])
  } else {
    as.character(paste0(dt_sites[[date_tz]], " ", dt_sites[[time_tz]]))
  }
  # ----------------------------------------------------------------------------
  # !!! Appply quality controls and filters. !!!
  dt_sites_filter <- dt_sites |>
    dplyr::as_tibble() |>
    dplyr::mutate(time = chr_time) |>
    dplyr::filter(.data[[date_tz]] %in% date_sequence, duration_keep)
  # ----------------------------------------------------------------------------
  # Columns always to be retained.
  chr_retain <- c("site_id", "Longitude", "Latitude", "Datum")
  # ----------------------------------------------------------------------------
  # Column retention.
  if (mode != "available-data") {
    # --------------------------------------------------------------------------
    # IDs and lat/lon only.
    dt_sites_v <- unique(dt_sites_filter[, chr_retain])
  } else {
    # --------------------------------------------------------------------------
    # Add time and data field, and "Event.Type" if daily data.
    # Retain measurement and quality-control fields for available data.
    chr_retain <- unique(c(
      chr_retain,
      "time",
      data_field,
      "POC",
      "Method.Code",
      "Units.of.Measure",
      if (resolution_temporal == "hourly") {
        c("Date.Local", "Method.Type", "Qualifier", "MDL")
      } else {
        c(
          "Sample.Duration",
          "Observation.Count",
          "Event.Type",
          "Pollutant.Standard"
        )
      }
    ))
    dt_sites_v <- dt_sites_filter |>
      dplyr::select(dplyr::all_of(chr_retain)) |>
      dplyr::distinct()
    # --------------------------------------------------------------------------
    if ("Event.Type" %in% chr_retain) {
      # excluding site-time with multiple event types
      # sites_vdup will be "subtracted" from the original sites_v
      dt_sites_vdup <- dt_sites_v |>
        dplyr::group_by(site_id, time) |>
        dplyr::filter(dplyr::n() > 1) |>
        dplyr::filter(!!dplyr::sym("Event.Type") == "Excluded") |>
        dplyr::ungroup()
      dt_sites_v <- dplyr::anti_join(
        dt_sites_v,
        dt_sites_vdup,
        by = c("site_id", "time", "Event.Type")
      )
    }
  }
  # ----------------------------------------------------------------------------
  # Ensure lon/lat column names.
  names(dt_sites_v)[2:3] <- c("lon", "lat")
  dt_sites_v <- data.table::as.data.table(dt_sites_v)
  # ----------------------------------------------------------------------------
  # Subset to CONUS.
  dt_sites_conus <- dt_sites_v[!grepl("^(02|15|72|78|6|80)", site_id), ]
  # --------------------------------------------------------------------------
  # Transform sites with NAD83 Datum to WGS84 for consistency.
  dt_sites_nad <- dt_sites_conus[dt_sites_conus$Datum == "NAD83", ]
  if (nrow(dt_sites_nad) > 0) {
    dt_sites_nad <- sf::st_as_sf(
      dt_sites_nad,
      remove = FALSE,
      coords = c("lon", "lat"),
      crs = "EPSG:4269"
    )
    dt_sites_nad <- sf::st_transform(dt_sites_nad, "EPSG:4326")
    dt_sites_nad$lon <- sf::st_coordinates(dt_sites_nad)[, 1]
    dt_sites_nad$lat <- sf::st_coordinates(dt_sites_nad)[, 2]
    dt_sites_nad <- sf::st_drop_geometry(dt_sites_nad)
    dt_sites_nad <- data.table::as.data.table(dt_sites_nad)
  }
  # --------------------------------------------------------------------------
  # Combine native and transformed WGS84 records.
  dt_sites_wgs <- dt_sites_conus[dt_sites_conus$Datum == "WGS84"]
  dt_sites_final <- data.table::rbindlist(
    list(dt_sites_wgs, dt_sites_nad),
    fill = TRUE
  )
  # --------------------------------------------------------------------------
  # Retain all but Datum columns.
  dt_sites_final <- dt_sites_final[,
    grep("Datum", names(dt_sites_final), invert = TRUE),
    with = FALSE
  ]
  # --------------------------------------------------------------------------
  # Date-location mode returns unique locations expanded with dates.
  if (mode == "date-location") {
    dl_sequence <- if (resolution_temporal == "daily") {
      date_sequence
    } else {
      df_sequence <- expand.grid(date_sequence, time_sequence)
      paste0(df_sequence[, 1], " ", df_sequence[, 2])
    }
    dt_sites_final <- split(
      as.character(dl_sequence),
      as.character(dl_sequence)
    ) |>
      lapply(function(x) {
        fs_time <- dt_sites_final
        fs_time$time <- x
        return(fs_time)
      })
    dt_sites_final <- data.table::rbindlist(dt_sites_final, fill = TRUE)
  }
  # --------------------------------------------------------------------------
  # Available-data mode returns observed values within temporal range.
  if (mode == "available-data") {
    dt_sites_final <- unique(dt_sites_final)
  }
  # --------------------------------------------------------------------------
  # Switch format for return.
  vectsfdt_sites_return <- switch(
    return_format,
    terra = terra::vect(
      dt_sites_final,
      keepgeom = TRUE,
      crs = "EPSG:4326"
    ),
    sf = sf::st_as_sf(
      dt_sites_final,
      remove = FALSE,
      dim = "XY",
      coords = c("lon", "lat"),
      crs = "EPSG:4326"
    ),
    data.table = dt_sites_final
  )
  # --------------------------------------------------------------------------
  # Apply cropping extent for sf/terra returns.
  if (!is.null(extent)) {
    if (return_format == "data.table") {
      warning(
        "Extent is not applicable for data.table. Returning data.table...\n"
      )
      return(vectsfdt_sites_return)
    }
    vectsfdt_sites_return <- apply_extent(vectsfdt_sites_return, extent)
  }
  # --------------------------------------------------------------------------
  vectsfdt_sites_return
}
