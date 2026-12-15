################################################################################
#' Plan missing covariate calculations
#'
#' Compare requested sites and periods with completed coverage. Hourly times
#' use UTC hour buckets, daily times use UTC dates, annual times use years, and
#' static coverage has no time dimension. Calculations and output files
#' are not modified.
#'
#' @param request Named list containing source, sites, and optionally time,
#'   resolution, variables, and settings. Sites must have a unique site_id and
#'   either sf geometry or location columns. Resolution is inferred from time:
#'   POSIXct or UTC datetime strings are hourly, Date or ISO date strings are
#'   daily, integer years are annual, and NULL is static. An explicit resolution
#'   can be hourly, daily, annual, or static. Time lists individual periods,
#'   not range endpoints. Datetime strings use YYYY-MM-DD HH:MM:SS or
#'   YYYY-MM-DDTHH:MM:SSZ; typed POSIXct values may use any timezone.
#'   The variables field names output columns; NULL treats the
#'   source as one calculation. Settings is a named list of value-changing
#'   settings and source/calculation versions; include CRS for
#'   plain site tables.
#' @param coverage A result from \code{\link{coverage}()}, a list of completion
#'   records or completion-record files, a directory of coverage_*.qs records,
#'   or a nested list combining these inputs. Legacy records contain request,
#'   paths (individual output files), and complete = TRUE and assert coverage of
#'   their site/period/variable combinations. Records written by commit() also
#'   verify file size and modification time. NULL or character()
#'   means no coverage.
#' @param batch Optional maximum number of periods per missing task. Otherwise,
#'   adjacent requested periods with identical missing sites are grouped.
#'
#' @return A list with the normalized request, missing calculation requests,
#'   compact reuse records (site row indices into request$sites, observed time,
#'   variables, paths, and record index), invalid record indices and reasons,
#'   and summary counts of requested, reused, and missing site-period-variable
#'   combinations. Static coverage counts each site once per variable. Reused
#'   geometry is stored once in request, rather than copied into every record.
#' @export
plan <- function(
  request,
  coverage = NULL,
  batch = NULL
) {
  # ----------------------------------------------------------------------------
  # Normalize the request and accept compact or legacy completion records.
  list_wanted <- plan_normalize(request)
  list_request <- list_wanted$request
  checkmate::assert_int(batch, lower = 1L, null.ok = TRUE)
  int_batch <- if (is.null(batch)) Inf else batch
  df_invalid <- data.frame(record = integer(), reason = character())
  list_reference <- NULL
  list_coverage <- plan_records(coverage)
  # ----------------------------------------------------------------------------
  # Validate completed records and retain sites whose locations still match.
  list_records <- list()
  df_previous_sites <- NULL
  int_match <- int_same_location <- integer()
  for (int_i in seq_along(list_coverage)) {
    list_record <- list_coverage[[int_i]]
    chr_reason <- NULL
    if (!checkmate::test_list(list_record) || !isTRUE(list_record$complete)) {
      chr_reason <- "Missing or incomplete completion record."
      if (is.list(list_record) && checkmate::test_string(list_record$reason)) {
        chr_reason <- list_record$reason
      }
    } else {
      list_previous <- tryCatch(
        plan_normalize(list_record$request, list_reference),
        error = function(cnd_error) cnd_error
      )
      if (inherits(list_previous, "error")) {
        chr_reason <- conditionMessage(list_previous)
      } else if (
        !identical(list_previous$request$source, list_request$source) ||
          !identical(list_previous$request$settings, list_request$settings) ||
          !identical(list_previous$request$resolution, list_request$resolution)
      ) {
        chr_reason <- "Different source, settings, or temporal resolution."
      } else if (
        !checkmate::test_character(
          list_record$paths,
          min.len = 1L,
          any.missing = FALSE
        ) ||
          !checkmate::test_file_exists(list_record$paths)
      ) {
        chr_reason <- "Missing output files or unexpanded dataset directory."
      } else if (!plan_files_current(list_record)) {
        chr_reason <- "Output files changed since coverage was validated."
      }
    }
    if (!is.null(chr_reason)) {
      df_invalid <- rbind(
        df_invalid,
        data.frame(record = int_i, reason = chr_reason)
      )
      next
    }
    list_reference <- list_previous
    if (!identical(df_previous_sites, list_previous$request$sites)) {
      df_previous_sites <- list_previous$request$sites
      int_match <- match(list_request$sites$site_id, df_previous_sites$site_id)
      int_same_location <- which(!is.na(int_match))
      int_same_location <- int_same_location[vapply(
        int_same_location,
        function(int_j) {
          identical(
            list_wanted$locations[[int_j]],
            list_previous$locations[[int_match[int_j]]]
          )
        },
        logical(1)
      )]
    }
    int_same <- int_same_location
    if (!is.null(list_record$site_index)) {
      checkmate::assert_integerish(
        list_record$site_index,
        lower = 1L,
        upper = nrow(df_previous_sites),
        any.missing = FALSE,
        unique = TRUE
      )
      int_same <- int_same[int_match[int_same] %in% list_record$site_index]
    }
    if (!length(int_same)) {
      next
    }
    int_periods <- if (list_request$resolution == "static") {
      1L
    } else {
      match(list_previous$request$time, list_request$time)
    }
    int_periods <- sort(unique(int_periods[!is.na(int_periods)]))
    if (!length(int_periods)) {
      next
    }
    list_records[[length(list_records) + 1L]] <- list(
      record = int_i,
      sites = int_same,
      periods = int_periods,
      variables = list_previous$request$variables,
      paths = unique(list_record$paths)
    )
  }
  # ----------------------------------------------------------------------------
  # Index records by period without expanding a full site-time table.
  int_nperiods <- if (list_request$resolution == "static") {
    1L
  } else {
    length(list_request$time)
  }
  list_by_period <- vector("list", int_nperiods)
  for (int_i in seq_along(list_records)) {
    for (int_period in list_records[[int_i]]$periods) {
      list_by_period[[int_period]] <- c(list_by_period[[int_period]], int_i)
    }
  }
  list_variables <- if (is.null(list_request$variables)) {
    list(NULL)
  } else {
    as.list(list_request$variables)
  }
  list_missing <- list_reuse <- list()
  dbl_reused <- 0
  # ----------------------------------------------------------------------------
  # Compare actual coverage and group periods with the same missing sites.
  for (int_variable in seq_along(list_variables)) {
    chr_variable <- list_variables[[int_variable]]
    int_last_missing <- 0L
    int_reuse_index <- integer(length(list_records))
    for (int_period in seq_len(int_nperiods)) {
      lgl_covered <- rep(FALSE, nrow(list_request$sites))
      for (int_record in list_by_period[[int_period]]) {
        list_record <- list_records[[int_record]]
        lgl_variable_match <- if (is.null(chr_variable)) {
          is.null(list_record$variables)
        } else {
          chr_variable %in% list_record$variables
        }
        if (!lgl_variable_match) {
          next
        }
        checkmate::assert_false(
          any(lgl_covered[list_record$sites]),
          .var.name = "Overlapping coverage records for requested keys"
        )
        lgl_covered[list_record$sites] <- TRUE
        if (int_reuse_index[int_record] == 0L) {
          int_reuse_index[int_record] <- length(list_reuse) + 1L
          list_reuse[[int_reuse_index[int_record]]] <- list(
            record = list_record$record,
            sites = list_record$sites,
            periods = integer(),
            variable = chr_variable,
            paths = list_record$paths
          )
        }
        int_index <- int_reuse_index[int_record]
        list_reuse[[int_index]]$periods <- c(
          list_reuse[[int_index]]$periods,
          int_period
        )
      }
      dbl_reused <- dbl_reused + sum(lgl_covered)
      int_missing <- which(!lgl_covered)
      if (!length(int_missing)) {
        int_last_missing <- 0L
        next
      }
      lgl_append <- int_last_missing > 0L &&
        identical(list_missing[[int_last_missing]]$sites, int_missing) &&
        length(list_missing[[int_last_missing]]$periods) < int_batch
      if (!lgl_append) {
        int_last_missing <- length(list_missing) + 1L
        list_missing[[int_last_missing]] <- list(
          sites = int_missing,
          periods = integer(),
          variable = chr_variable
        )
      }
      list_missing[[int_last_missing]]$periods <- c(
        list_missing[[int_last_missing]]$periods,
        int_period
      )
    }
  }
  # ----------------------------------------------------------------------------
  # Materialize missing tasks and retain compact site references
  # for reused work.
  fn_subset_request <- function(list_group) {
    list_task <- list_request
    if (length(list_group$sites) != nrow(list_request$sites)) {
      list_task$sites <- list_request$sites[list_group$sites, , drop = FALSE]
    }
    list_task["time"] <- list(
      if (list_request$resolution == "static") {
        NULL
      } else {
        list_request$time[list_group$periods]
      }
    )
    list_task["variables"] <- list(list_group$variable)
    list_task
  }
  list_missing <- lapply(list_missing, fn_subset_request)
  list_reuse <- lapply(list_reuse, function(list_group) {
    list(
      record = list_group$record,
      sites = list_group$sites,
      time = if (list_request$resolution == "static") {
        NULL
      } else {
        list_request$time[list_group$periods]
      },
      variables = list_group$variable,
      paths = list_group$paths
    )
  })
  dbl_total <- as.double(nrow(list_request$sites)) *
    int_nperiods *
    length(list_variables)
  list(
    request = list_request,
    missing = list_missing,
    reuse = list_reuse,
    invalid = df_invalid,
    summary = c(
      requested = dbl_total,
      reused = dbl_reused,
      missing = dbl_total - dbl_reused
    )
  )
}
################################################################################
# Read completion metadata and compact coverage through one shared interface.
plan_records <- function(input) {
  # ----------------------------------------------------------------------------
  # Track metadata paths so repeated inputs are read only once.
  chr_seen <- character()
  fn_read <- function(obj_input) {
    if (is.null(obj_input)) return(list())
    if (inherits(obj_input, "beethoven_coverage")) {
      list_request <- plan_normalize(obj_input$request)$request
      list_records <- lapply(obj_input$records, function(list_record) {
        list_previous <- list_request
        list_previous["time"] <- list(list_record$time)
        list_previous["variables"] <- list(list_record$variables)
        list_result <- list(
          request = list_previous, paths = list_record$paths, complete = TRUE,
          site_index = list_record$sites
        )
        if (!is.null(obj_input$files)) {
          list_result$files <- obj_input$files[
            obj_input$files$path %in% list_record$paths, , drop = FALSE
          ]
        }
        list_result
      })
      list_invalid <- lapply(obj_input$invalid$reason, function(chr_reason) {
        list(complete = FALSE, reason = chr_reason)
      })
      return(c(list_records, list_invalid))
    }
    if (
      is.list(obj_input) &&
        any(c("request", "paths", "complete") %in% names(obj_input))
    ) {
      return(list(obj_input))
    }
    if (is.list(obj_input) && !is.data.frame(obj_input)) {
      return(do.call(c, lapply(obj_input, fn_read)))
    }
    checkmate::assert_character(obj_input, any.missing = FALSE, min.chars = 1L)
    list_records <- list()
    for (chr_path in obj_input) {
      if (dir.exists(chr_path)) {
        list_records <- c(list_records, fn_read(sort(list.files(
          chr_path, pattern = "^coverage_.*\\.qs$", full.names = TRUE
        ))))
        next
      }
      # A new metadata directory has no completed records yet.
      if (!file.exists(chr_path) && !grepl("\\.qs$", chr_path)) next
      chr_identity <- normalizePath(chr_path, mustWork = FALSE)
      if (chr_identity %in% chr_seen) next
      chr_seen <<- c(chr_seen, chr_identity)
      list_file <- tryCatch(
        fn_read(qs2::qs_read(chr_path)),
        error = function(cnd_error) list(list(
          complete = FALSE,
          reason = paste(chr_path, conditionMessage(cnd_error), sep = ": ")
        ))
      )
      list_records <- c(list_records, list_file)
    }
    list_records
  }
  list_records <- fn_read(input)
  if (is.null(list_records)) list() else list_records
}
################################################################################
# Capture lightweight file identity without hashing large Parquet datasets.
plan_file_info <- function(chr_paths) {
  checkmate::assert_character(chr_paths, any.missing = FALSE)
  if (!length(chr_paths)) {
    return(data.frame(path = character(), size = numeric(), mtime = numeric()))
  }
  checkmate::assert_file_exists(chr_paths)
  chr_paths <- sort(unique(normalizePath(chr_paths, mustWork = TRUE)))
  df_info <- file.info(chr_paths)
  checkmate::assert_numeric(df_info$size, any.missing = FALSE, finite = TRUE)
  checkmate::assert_posixct(df_info$mtime, any.missing = FALSE)
  data.frame(
    path = chr_paths, size = as.numeric(df_info$size),
    mtime = as.numeric(df_info$mtime)
  )
}
################################################################################
# Reject a recorded file that was replaced or modified after validation.
plan_files_current <- function(list_record) {
  if (is.null(list_record$files)) return(TRUE)
  tryCatch({
    df_current <- plan_file_info(list_record$paths)
    df_saved <- as.data.frame(list_record$files)
    checkmate::assert_names(
      names(df_saved), identical.to = c("path", "size", "mtime")
    )
    checkmate::assert_character(
      df_saved$path,
      any.missing = FALSE,
      unique = TRUE
    )
    checkmate::assert_set_equal(df_saved$path, df_current$path)
    df_saved <- df_saved[match(df_current$path, df_saved$path), , drop = FALSE]
    rownames(df_saved) <- NULL
    identical(df_current, df_saved)
  }, error = function(cnd_error) FALSE)
}
################################################################################
# Normalize request metadata shared by planning and coverage inspection.
plan_normalize <- function(list_input, list_reference = NULL) {
  # ----------------------------------------------------------------------------
  # Validate request fields and calculation identity.
  checkmate::assert_list(list_input, names = "unique", .var.name = "request")
  checkmate::assert_names(
    names(list_input),
    subset.of = c(
      "source",
      "sites",
      "time",
      "resolution",
      "variables",
      "settings"
    ),
    must.include = c("source", "sites"),
    .var.name = "request fields"
  )
  checkmate::assert_string(list_input$source, min.chars = 1L)
  df_sites <- list_input$sites
  # ----------------------------------------------------------------------------
  # Reuse shared site metadata or normalize site identifiers and locations.
  if (
    !is.null(list_reference) &&
      identical(df_sites, list_reference$request$sites)
  ) {
    list_locations <- list_reference$locations
  } else {
    checkmate::assert_data_frame(df_sites)
    if (inherits(df_sites, "sf")) {
      df_sites <- sf::st_as_sf(df_sites)
    } else {
      df_sites <- as.data.frame(df_sites)
    }
    checkmate::assert_names(names(df_sites), must.include = "site_id")
    checkmate::assert_atomic_vector(
      df_sites$site_id,
      any.missing = FALSE,
      unique = TRUE
    )
    df_sites$site_id <- as.character(df_sites$site_id)
    checkmate::assert_character(
      df_sites$site_id,
      min.chars = 1L,
      any.missing = FALSE,
      unique = TRUE
    )
    df_sites <- df_sites[order(df_sites$site_id), , drop = FALSE]
    rownames(df_sites) <- NULL
    if (inherits(df_sites, "sf")) {
      chr_crs <- sf::st_crs(df_sites)$wkt
      checkmate::assert_string(chr_crs, min.chars = 1L)
      checkmate::assert_false(any(sf::st_is_empty(df_sites)))
      list_locations <- lapply(
        sf::st_as_binary(sf::st_geometry(df_sites)),
        function(raw_geometry) list(crs = chr_crs, geometry = raw_geometry)
      )
    } else {
      chr_columns <- sort(setdiff(names(df_sites), "site_id"))
      df_locations <- df_sites[, chr_columns, drop = FALSE]
      checkmate::assert_data_frame(
        df_locations,
        min.cols = 1L,
        any.missing = FALSE
      )
      list_locations <- lapply(seq_len(nrow(df_sites)), function(int_i) {
        lapply(df_locations, function(vec_column) vec_column[int_i])
      })
    }
  }
  # ----------------------------------------------------------------------------
  # Normalize periods, variable names, and calculation settings.
  list_time <- plan_time(list_input$time, list_input$resolution)
  checkmate::assert_true(
    list_time$resolution == "static" || length(list_time$time) > 0L,
    .var.name = "request$time (nonempty periods or integer years)"
  )
  chr_variables <- list_input$variables
  checkmate::assert_character(
    chr_variables,
    min.len = 1L,
    min.chars = 1L,
    any.missing = FALSE,
    null.ok = TRUE
  )
  list_settings <- if (is.null(list_input$settings)) {
    list()
  } else {
    list_input$settings
  }
  checkmate::assert_list(list_settings, names = "unique")
  list(
    request = list(
      source = list_input$source,
      sites = df_sites,
      time = if (is.null(list_time$time)) {
        NULL
      } else {
        sort(unique(list_time$time))
      },
      resolution = list_time$resolution,
      variables = if (is.null(chr_variables)) {
        NULL
      } else {
        sort(unique(chr_variables))
      },
      settings = if (length(list_settings)) {
        list_settings[order(names(list_settings))]
      } else {
        list()
      }
    ),
    locations = list_locations
  )
}
################################################################################
# Convert time keys to their temporal grain without expanding range endpoints.
plan_time <- function(
  vec_time,
  chr_resolution = NULL
) {
  # ----------------------------------------------------------------------------
  # Infer the grain from typed values or unambiguous ISO strings.
  if (is.null(chr_resolution)) {
    chr_resolution <- if (is.null(vec_time)) {
      "static"
    } else if (inherits(vec_time, "POSIXt")) {
      "hourly"
    } else if (inherits(vec_time, "Date")) {
      "daily"
    } else if (
      is.character(vec_time) &&
        length(vec_time) &&
        all(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", vec_time))
    ) {
      "daily"
    } else if (
      is.character(vec_time) &&
        length(vec_time) &&
        all(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}[ T]", vec_time))
    ) {
      "hourly"
    } else {
      "annual"
    }
  }
  checkmate::assert_choice(
    chr_resolution,
    c("hourly", "daily", "annual", "static")
  )
  if (chr_resolution == "static") {
    checkmate::assert_null(vec_time)
    return(list(time = NULL, resolution = chr_resolution))
  }
  checkmate::assert_atomic_vector(vec_time, any.missing = FALSE)
  # ----------------------------------------------------------------------------
  # Validate years and dates, preserving their integer and Date types.
  if (chr_resolution == "annual") {
    if (is.character(vec_time)) {
      checkmate::assert_character(vec_time, pattern = "^[0-9]{4}$")
      vec_time <- as.integer(vec_time)
    }
    checkmate::assert_integerish(
      vec_time,
      lower = 1L,
      upper = 9999L,
      tol = 0,
      any.missing = FALSE,
      .var.name = "time (integer years)"
    )
    vec_time <- as.integer(vec_time)
  } else if (chr_resolution == "daily") {
    if (inherits(vec_time, "POSIXt")) {
      vec_time <- as.Date(vec_time, tz = "UTC")
    } else if (is.character(vec_time)) {
      if (all(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", vec_time))) {
        vec_time <- as.Date(vec_time, format = "%Y-%m-%d")
      } else {
        vec_time <- as.Date(plan_time(vec_time, "hourly")$time, tz = "UTC")
      }
    }
    checkmate::assert_date(vec_time, any.missing = FALSE)
    checkmate::assert_numeric(as.numeric(vec_time), finite = TRUE)
  } else {
    # --------------------------------------------------------------------------
    # Interpret ISO datetime strings as UTC and map instants
    # to UTC hour buckets.
    if (is.character(vec_time)) {
      checkmate::assert_character(
        vec_time,
        pattern = paste0(
          "^[0-9]{4}-[0-9]{2}-[0-9]{2}[ T]",
          "([01][0-9]|2[0-3]):[0-5][0-9]:[0-5][0-9](\\.[0-9]+)?Z?$"
        )
      )
      chr_time <- sub("Z$", "", gsub("T", " ", vec_time, fixed = TRUE))
      vec_time <- as.POSIXct(
        chr_time,
        format = "%Y-%m-%d %H:%M:%OS",
        tz = "UTC"
      )
      checkmate::assert_posixct(vec_time, any.missing = FALSE)
      checkmate::assert_true(all(
        format(vec_time, "%Y-%m-%d %H:%M:%S", tz = "UTC") ==
          substr(chr_time, 1L, 19L)
      ))
    }
    checkmate::assert_posixct(vec_time, any.missing = FALSE)
    checkmate::assert_numeric(as.numeric(vec_time), finite = TRUE)
    vec_time <- as.POSIXct(
      floor(as.numeric(vec_time) / 3600) * 3600,
      origin = "1970-01-01",
      tz = "UTC"
    )
  }
  list(time = vec_time, resolution = chr_resolution)
}
