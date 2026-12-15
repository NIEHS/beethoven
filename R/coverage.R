################################################################################
#' Inspect covariate coverage in Parquet outputs
#'
#' Read actual site/period keys and column names from existing outputs. One
#' shared site table and compact groups of observed keys are returned for
#' \code{\link{plan}()}. A site's presence in one period never implies
#' coverage in another. DuckDB reads only key and filter columns, one file
#' at a time; covariate values are not collected. Output files and manifests
#' are not modified.
#'
#' @param input Parquet files, dataset directories, QS path manifests, or nested
#'   lists of these paths. Repeated paths are inspected once. Prefer the current
#'   manifest to a directory containing superseded output parts. Manifest paths
#'   are resolved from the working directory, as in the pipeline.
#' @param request A request as described in \code{\link{plan}()}. It supplies
#'   the scope to inspect and the original calculation's site locations and
#'   settings. Supply saved provenance when available: output keys cannot prove
#'   historical geometry, radii, source versions, or calculation settings.
#'   Passing the current request assumes those inputs were unchanged.
#'   Named settings$filters can restrict extra dimensions,
#'   for example list(level = "72") for GEOS.
#'   Variables must name output columns; NULL treats each file as an indivisible
#'   calculation. Existing rows with NA covariate values still count as covered.
#' @param site_id Site identifier column in the Parquet data.
#' @param time_id Temporal key column. Defaults to year for annual data,
#'   time for hourly data, and date or time for daily data.
#'   Static data use no time column.
#'
#' @return A beethoven_coverage list with request
#'   (shared normalized provenance),
#'   records (site indices, observed periods, available variables, and file
#'   paths), files (validated size and modification time), and invalid
#'   (input indices and reasons). Missing or unreadable
#'   files and invalid keys are reported and do not contribute coverage.
#'   Duplicate site/period keys after filtering and temporal bucketing
#'   invalidate that file. Overlapping records from different files
#'   are rejected by plan().
#' @examples
#' \dontrun{
#' list_request <- list(
#'   source = "nlcd",
#'   sites = sf::st_as_sf(
#'     qs2::qs_read("output/train/sites/sf_train_sites_sp.qs")
#'   ),
#'   time = qs2::qs_read("output/init/int_init_years.qs"),
#'   settings = list(radii = c(1000L, 5000L, 10000L))
#' )
#' list_coverage <- coverage(
#'   "output/train/feat/db_train_feat_nlcd_sptmpl.qs", list_request
#' )
#' plan(list_request, list_coverage)$summary
#' }
#' @export
coverage <- function(input, request, site_id = "site_id", time_id = NULL) {
  # ----------------------------------------------------------------------------
  # Normalize calculation provenance and validate key-column selections.
  list_request <- plan_normalize(request)$request
  checkmate::assert_string(site_id, min.chars = 1L)
  checkmate::assert_string(time_id, min.chars = 1L, null.ok = TRUE)
  if (list_request$resolution == "static") {
    checkmate::assert_null(time_id)
  }
  list_filters <- list_request$settings$filters
  if (is.null(list_filters)) {
    list_filters <- list()
  }
  checkmate::assert_list(list_filters, names = "unique")
  for (vec_filter in list_filters) {
    checkmate::assert_atomic_vector(
      vec_filter,
      min.len = 1L,
      any.missing = FALSE
    )
  }
  chr_pending <- unlist(input, use.names = FALSE)
  checkmate::assert_character(
    chr_pending,
    any.missing = FALSE,
    min.chars = 1L,
    null.ok = TRUE
  )
  chr_seen <- chr_files <- character()
  df_invalid <- data.frame(record = integer(), reason = character())
  # ----------------------------------------------------------------------------
  # Expand active manifests and dataset directories without trusting filenames.
  while (length(chr_pending)) {
    chr_path <- chr_pending[1L]
    chr_pending <- chr_pending[-1L]
    chr_identity <- normalizePath(chr_path, mustWork = FALSE)
    if (chr_identity %in% chr_seen) {
      next
    }
    chr_seen <- c(chr_seen, chr_identity)
    if (dir.exists(chr_path)) {
      chr_pending <- c(
        chr_pending,
        sort(list.files(
          chr_path,
          pattern = "\\.parquet$",
          recursive = TRUE,
          full.names = TRUE
        ))
      )
    } else if (grepl("\\.qs$", chr_path)) {
      obj_manifest <- tryCatch(
        {
          chr_contents <- unlist(qs2::qs_read(chr_path), use.names = FALSE)
          checkmate::assert_character(
            chr_contents,
            any.missing = FALSE,
            min.chars = 1L,
            null.ok = TRUE
          )
          chr_contents
        },
        error = function(cnd_error) cnd_error
      )
      if (inherits(obj_manifest, "error")) {
        df_invalid <- rbind(
          df_invalid,
          data.frame(
            record = length(chr_seen),
            reason = paste(chr_path, conditionMessage(obj_manifest), sep = ": ")
          )
        )
      } else {
        chr_pending <- c(chr_pending, obj_manifest)
      }
    } else {
      chr_files <- c(chr_files, chr_identity)
    }
  }
  # ----------------------------------------------------------------------------
  # Query Parquet keys in an isolated in-memory database,
  # including string views.
  checkmate::assert_true(requireNamespace("DBI", quietly = TRUE))
  checkmate::assert_true(requireNamespace("duckdb", quietly = TRUE))
  con_keys <- DBI::dbConnect(
    duckdb::duckdb(shared_home = FALSE),
    dbdir = ":memory:"
  )
  on.exit(DBI::dbDisconnect(con_keys, shutdown = TRUE), add = TRUE)
  DBI::dbExecute(con_keys, "SET threads = 1")
  DBI::dbWriteTable(
    con_keys,
    "requested_sites",
    data.frame(site_id = list_request$sites$site_id)
  )
  fn_read_file <- function(chr_path) {
    # --------------------------------------------------------------------------
    # Inspect the schema and resolve the temporal key and available variables.
    checkmate::assert_file_exists(chr_path)
    chr_relation <- paste0(
      "read_parquet(",
      DBI::dbQuoteString(con_keys, chr_path),
      ")"
    )
    df_schema <- DBI::dbGetQuery(
      con_keys,
      paste("DESCRIBE SELECT * FROM", chr_relation)
    )
    chr_columns <- df_schema$column_name
    chr_time_id <- time_id
    if (is.null(chr_time_id)) {
      chr_time_id <- switch(
        list_request$resolution,
        annual = "year",
        hourly = "time",
        daily = if ("date" %in% chr_columns) "date" else "time",
        static = NULL
      )
    }
    checkmate::assert_names(
      chr_columns,
      must.include = c(site_id, chr_time_id, names(list_filters))
    )
    chr_variables <- if (is.null(list_request$variables)) {
      NULL
    } else {
      intersect(list_request$variables, chr_columns)
    }
    if (!is.null(list_request$variables) && !length(chr_variables)) {
      return(list())
    }
    # --------------------------------------------------------------------------
    # Project only keys and apply explicitly configured extra-dimension filters.
    chr_site_sql <- paste0(
      "CAST(",
      DBI::dbQuoteIdentifier(con_keys, site_id),
      " AS VARCHAR)"
    )
    chr_select <- paste(chr_site_sql, "AS site_id")
    if (!is.null(chr_time_id)) {
      chr_select <- paste0(
        chr_select,
        ", ",
        DBI::dbQuoteIdentifier(con_keys, chr_time_id),
        " AS time"
      )
    }
    chr_where <- paste(chr_site_sql, "IN (SELECT site_id FROM requested_sites)")
    for (chr_filter in names(list_filters)) {
      chr_values <- paste(
        DBI::dbQuoteLiteral(con_keys, list_filters[[chr_filter]]),
        collapse = ", "
      )
      chr_where <- c(
        chr_where,
        paste0(
          DBI::dbQuoteIdentifier(con_keys, chr_filter),
          " IN (",
          chr_values,
          ")"
        )
      )
    }
    df_keys <- DBI::dbGetQuery(
      con_keys,
      paste(
        "SELECT",
        chr_select,
        "FROM",
        chr_relation,
        "WHERE",
        paste(chr_where, collapse = " AND ")
      )
    )
    checkmate::assert_character(df_keys$site_id, any.missing = FALSE)
    if (!nrow(df_keys)) {
      return(list())
    }
    int_sites <- match(df_keys$site_id, list_request$sites$site_id)
    if (list_request$resolution == "static") {
      int_periods <- rep(1L, nrow(df_keys))
    } else {
      vec_time <- plan_time(df_keys$time, list_request$resolution)$time
      int_periods <- match(vec_time, list_request$time)
    }
    lgl_keep <- !is.na(int_sites) & !is.na(int_periods)
    df_keys <- data.frame(
      site = int_sites[lgl_keep],
      period = int_periods[lgl_keep]
    )
    checkmate::assert_true(
      data.table::uniqueN(df_keys) == nrow(df_keys),
      .var.name = paste0(
        "unique site/period keys after bucketing ",
        "(use settings$filters for extra dimensions)"
      )
    )
    # --------------------------------------------------------------------------
    # Group equal observed site sets without implying a site-time cross product.
    list_sites <- split(df_keys$site, df_keys$period)
    list_records <- list()
    for (chr_period in names(list_sites)) {
      int_sites <- sort(list_sites[[chr_period]])
      int_period <- as.integer(chr_period)
      int_last <- length(list_records)
      lgl_append <- int_last > 0L &&
        identical(list_records[[int_last]]$sites, int_sites)
      if (!lgl_append) {
        int_last <- int_last + 1L
        list_records[[int_last]] <- list(
          sites = int_sites,
          periods = integer(),
          variables = chr_variables,
          paths = chr_path
        )
      }
      list_records[[int_last]]$periods <- c(
        list_records[[int_last]]$periods,
        int_period
      )
    }
    lapply(list_records, function(list_record) {
      list_record["time"] <- list(
        if (list_request$resolution == "static") {
          NULL
        } else {
          list_request$time[list_record$periods]
        }
      )
      list_record$periods <- NULL
      list_record
    })
  }
  # ----------------------------------------------------------------------------
  # Retain valid coverage and report files that cannot establish completed keys.
  list_records <- list()
  df_files <- plan_file_info(character())
  for (int_i in seq_along(chr_files)) {
    list_file <- tryCatch(
      {
        df_before <- plan_file_info(chr_files[int_i])
        list_records_file <- fn_read_file(chr_files[int_i])
        checkmate::assert_true(
          identical(df_before, plan_file_info(chr_files[int_i])),
          .var.name = "output file unchanged during coverage inspection"
        )
        list(records = list_records_file, files = df_before)
      },
      error = function(cnd_error) cnd_error
    )
    if (inherits(list_file, "error")) {
      df_invalid <- rbind(
        df_invalid,
        data.frame(
          record = int_i,
          reason = paste(
            chr_files[int_i],
            conditionMessage(list_file),
            sep = ": "
          )
        )
      )
    } else {
      list_records <- c(list_records, list_file$records)
      if (length(list_file$records))
        df_files <- rbind(df_files, list_file$files)
    }
  }
  structure(
    list(
      request = list_request, records = list_records,
      files = df_files, invalid = df_invalid
    ),
    class = c("beethoven_coverage", "list")
  )
}
