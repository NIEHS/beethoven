################################################################################
# Open a Parquet dataset for validation and streaming.
#' Open a Parquet dataset through DuckDB
#'
#' Create an in-memory DuckDB connection with a temporary view named
#' `parquet_data`. Columns are matched by name across the input files.
#' No rows are collected into R by this function.
#'
#' @param input Character vector of existing Parquet files or directories.
#'   Directories are searched recursively for `.parquet` files. Repeated
#'   file paths are removed after resolving them to absolute paths.
#'
#' @details
#' Requires DBI and DuckDB. The connection uses one query thread. Query
#' `parquet_data` for validation, or inspect its fields with
#' [DBI::dbListFields()], before calling [parquet_reader()].
#' Close the connection with [parquet_close()] when finished.
#'
#' @return A DuckDB connection containing the `parquet_data` view.
#' @seealso [parquet_reader()], [parquet_close()]
#' @export
parquet_connect <- function(input) {
  # ----------------------------------------------------------------------------
  # Validate and resolve the input files.
  rlang::check_installed(c("DBI", "duckdb"))
  checkmate::assert_character(input, any.missing = FALSE, min.len = 1L)
  chr_files <- unlist(
    lapply(input, function(chr_path) {
      if (dir.exists(chr_path)) {
        list.files(
          chr_path,
          pattern = "\\.parquet$",
          full.names = TRUE,
          recursive = TRUE
        )
      } else {
        chr_path
      }
    }),
    use.names = FALSE
  )
  checkmate::assert_character(chr_files, min.len = 1L)
  checkmate::assert_file_exists(chr_files)
  chr_files <- unique(normalizePath(chr_files, winslash = "/", mustWork = TRUE))
  # ----------------------------------------------------------------------------
  # Create the view and release the connection if setup fails.
  db_connection <- DBI::dbConnect(
    duckdb::duckdb(shared_home = FALSE),
    dbdir = ":memory:",
    config = list(threads = "1")
  )
  lgl_ready <- FALSE
  on.exit(
    {
      if (!lgl_ready) {
        DBI::dbDisconnect(db_connection, shutdown = TRUE)
      }
    },
    add = TRUE
  )
  DBI::dbExecute(
    db_connection,
    paste0(
      "CREATE TEMP VIEW parquet_data AS SELECT * FROM read_parquet([",
      paste(DBI::dbQuoteString(db_connection, chr_files), collapse = ", "),
      "], union_by_name = true)"
    )
  )
  lgl_ready <- TRUE
  db_connection
}

################################################################################
# Stream selected columns in bounded Arrow record batches.
#' Stream Parquet rows in bounded batches
#'
#' Select columns from a connection created by [parquet_connect()] and
#' return an Arrow record-batch reader without collecting all rows into R.
#'
#' @param connection DuckDB connection returned by [parquet_connect()].
#' @param columns Character vector of column names, in the required order.
#'   All requested columns must exist. `NULL` selects every available column.
#' @param batch Maximum number of rows per returned batch; defaults to 5,000.
#'
#' @details
#' Requires Arrow in addition to DBI and DuckDB. DuckDB decodes the Parquet
#' files, so Arrow's Parquet compression codecs are not used.
#' Call `reader$read_next_batch()` on the returned reader until it returns
#' `NULL`. Complete other queries before opening the reader, and do not
#' issue further queries on its connection until it has been closed.
#' Batch size bounds the rows passed into R; it is not a total memory limit
#' for DuckDB or subsequent calculations. Row order is not guaranteed.
#'
#' @return A list with `connection`, `result`, and `reader` handles.
#'   Pass the list to [parquet_close()] after processing or stopping early.
#'   If reader setup fails, the connection remains available for cleanup.
#' @seealso [parquet_connect()], [parquet_close()]
#' @export
parquet_reader <- function(
  connection,
  columns = NULL,
  batch = 5000L
) {
  # ----------------------------------------------------------------------------
  # Validate the connection, requested columns, and batch size.
  rlang::check_installed(c("DBI", "duckdb", "arrow"))
  checkmate::assert_class(connection, "duckdb_connection")
  checkmate::assert_true(DBI::dbIsValid(connection))
  checkmate::assert_count(batch, positive = TRUE)
  chr_available <- DBI::dbListFields(connection, "parquet_data")
  if (is.null(columns)) {
    columns <- chr_available
  }
  checkmate::assert_character(
    columns,
    any.missing = FALSE,
    min.len = 1L,
    unique = TRUE
  )
  checkmate::assert_subset(columns, chr_available)
  # ----------------------------------------------------------------------------
  # Open the query and release its result if reader setup fails.
  db_result <- DBI::dbSendQuery(
    connection,
    paste0(
      "SELECT ",
      paste(DBI::dbQuoteIdentifier(connection, columns), collapse = ", "),
      " FROM parquet_data"
    ),
    arrow = TRUE
  )
  lgl_ready <- FALSE
  on.exit(
    {
      if (!lgl_ready) {
        DBI::dbClearResult(db_result)
      }
    },
    add = TRUE
  )
  db_reader <- duckdb::duckdb_fetch_record_batch(db_result, chunk_size = batch)
  lgl_ready <- TRUE
  list(connection = connection, result = db_result, reader = db_reader)
}

################################################################################
# Release the reader, query, and connection.
#' Close a Parquet reader or connection
#'
#' Release the resources opened by [parquet_reader()] or [parquet_connect()].
#' An already disconnected connection can safely be closed again.
#'
#' @param reader List returned by [parquet_reader()], or a connection returned
#'   by [parquet_connect()] if no reader was opened.
#'
#' @return Invisibly, `NULL`.
#' @seealso [parquet_connect()], [parquet_reader()]
#' @export
parquet_close <- function(reader) {
  # ----------------------------------------------------------------------------
  # Identify the connection and allow repeated cleanup.
  rlang::check_installed("DBI")
  if (is.list(reader)) {
    checkmate::assert_names(
      names(reader),
      must.include = c("connection", "result", "reader")
    )
    db_connection <- reader$connection
  } else {
    db_connection <- reader
  }
  checkmate::assert_class(db_connection, "duckdb_connection")
  if (!DBI::dbIsValid(db_connection)) {
    return(invisible(NULL))
  }
  # ----------------------------------------------------------------------------
  # Disconnect even if closing the reader or clearing its result fails.
  on.exit(DBI::dbDisconnect(db_connection, shutdown = TRUE), add = TRUE)
  if (is.list(reader)) {
    reader$reader$Close()
    if (DBI::dbIsValid(reader$result)) {
      DBI::dbClearResult(reader$result)
    }
  }
  invisible(NULL)
}
