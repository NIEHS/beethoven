################################################################################
# --- Write compressed files with differing schemas and quoted names -----------
fn_parquet_fixture <- function() {
  testthat::skip_if_not_installed("DBI")
  testthat::skip_if_not_installed("duckdb", minimum_version = "2.0.0")
  testthat::skip_if_not_installed("arrow")
  chr_directory <- withr::local_tempdir(.local_envir = parent.frame())
  chr_files <- file.path(
    chr_directory, c("first's file.parquet", "second.parquet")
  )
  df_first <- data.frame(
    site_id = letters[1:3],
    time = as.POSIXct("2020-01-01", tz = "UTC") + seq_len(3L) * 3600,
    value = c(1, NA, 3),
    first_only = c(10, 20, 30)
  )
  df_second <- data.frame(
    site_id = letters[4:7],
    time = as.POSIXct("2020-01-01", tz = "UTC") + 4:7 * 3600,
    value = c(4, 5, 6, 7),
    second_only = c(40, 50, 60, 70)
  )
  names(df_first)[3L] <- names(df_second)[3L] <- 'release "A"'
  # --- Match the timezone-free TIMESTAMP written by DuckDB --------------------
  attr(df_first$time, "tzone") <- attr(df_second$time, "tzone") <- ""
  db_connection <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
  on.exit(DBI::dbDisconnect(db_connection, shutdown = TRUE), add = TRUE)
  for (int_i in seq_along(chr_files)) {
    DBI::dbWriteTable(
      db_connection, "fixture", list(df_first, df_second)[[int_i]],
      overwrite = TRUE
    )
    DBI::dbExecute(db_connection, paste0(
      "COPY fixture TO ", DBI::dbQuoteString(db_connection, chr_files[int_i]),
      " (FORMAT PARQUET, COMPRESSION ZSTD)"
    ))
  }
  list(
    directory = chr_directory,
    files = chr_files,
    expected = as.data.frame(data.table::rbindlist(
      list(df_first, df_second), fill = TRUE
    ))
  )
}
# --- Preserve selected columns, values, and rows across bounded batches -------
testthat::test_that("Parquet streaming preserves data and bounds each batch", {
  list_fixture <- fn_parquet_fixture()
  db_connection <- beethoven::parquet_connect(list_fixture$files)
  withr::defer(beethoven::parquet_close(db_connection))
  chr_columns <- c('release "A"', "site_id", "time")
  list_reader <- beethoven::parquet_reader(
    db_connection, columns = chr_columns, batch = 2L
  )
  withr::defer(beethoven::parquet_close(list_reader))
  list_batches <- list()
  repeat {
    db_batch <- list_reader$reader$read_next_batch()
    if (is.null(db_batch)) {
      break
    }
    df_batch <- as.data.frame(db_batch)
    testthat::expect_lte(nrow(df_batch), 2L)
    testthat::expect_identical(names(df_batch), chr_columns)
    list_batches[[length(list_batches) + 1L]] <- df_batch
  }
  testthat::expect_length(list_batches, 4L)
  df_actual <- do.call(rbind, list_batches)
  df_actual <- df_actual[order(df_actual$site_id), ]
  rownames(df_actual) <- NULL
  testthat::expect_equal(df_actual, list_fixture$expected[, chr_columns])
  beethoven::parquet_close(list_reader)
  testthat::expect_false(DBI::dbIsValid(list_reader$result))
  testthat::expect_false(DBI::dbIsValid(db_connection))
  testthat::expect_silent(beethoven::parquet_close(list_reader))
})
# --- Resolve dataset directories and match fields without repeating files -----
testthat::test_that("directories and repeated paths produce a combined view", {
  list_fixture <- fn_parquet_fixture()
  db_connection <- beethoven::parquet_connect(c(
    list_fixture$directory, list_fixture$files
  ))
  withr::defer(beethoven::parquet_close(db_connection))
  testthat::expect_equal(
    DBI::dbGetQuery(db_connection, "SELECT COUNT(*) AS n FROM parquet_data")$n,
    7
  )
  testthat::expect_setequal(
    DBI::dbListFields(db_connection, "parquet_data"),
    names(list_fixture$expected)
  )
  list_reader <- beethoven::parquet_reader(db_connection, batch = 10L)
  withr::defer(beethoven::parquet_close(list_reader))
  df_actual <- as.data.frame(list_reader$reader$read_next_batch())
  df_actual <- df_actual[order(df_actual$site_id), ]
  rownames(df_actual) <- NULL
  testthat::expect_equal(df_actual, list_fixture$expected)
  testthat::expect_null(list_reader$reader$read_next_batch())
})
# --- Reject invalid requests while leaving the connection available -----------
testthat::test_that("invalid columns and batch sizes fail before streaming", {
  list_fixture <- fn_parquet_fixture()
  db_connection <- beethoven::parquet_connect(list_fixture$files)
  withr::defer(beethoven::parquet_close(db_connection))
  testthat::expect_error(beethoven::parquet_reader(db_connection, "absent"))
  testthat::expect_error(beethoven::parquet_reader(db_connection, character()))
  testthat::expect_error(beethoven::parquet_reader(
    db_connection, c("site_id", "site_id")
  ))
  testthat::expect_error(beethoven::parquet_reader(db_connection, batch = 0L))
  testthat::expect_error(beethoven::parquet_reader(db_connection, batch = 1.5))
  testthat::expect_true(DBI::dbIsValid(db_connection))
  beethoven::parquet_close(db_connection)
  testthat::expect_silent(beethoven::parquet_close(db_connection))
  testthat::expect_error(beethoven::parquet_reader(db_connection))
})
# --- Release the query when Arrow reader creation fails -----------------------
testthat::test_that("failed reader setup clears its query and permits retry", {
  testthat::skip_if_not_installed("testthat", minimum_version = "3.2.0")
  list_fixture <- fn_parquet_fixture()
  db_connection <- beethoven::parquet_connect(list_fixture$files)
  withr::defer(beethoven::parquet_close(db_connection))
  db_result <- NULL
  testthat::with_mocked_bindings(
    testthat::expect_error(
      beethoven::parquet_reader(db_connection, batch = 2L),
      "fixture reader setup failure"
    ),
    duckdb_fetch_record_batch = function(res, chunk_size) {
      db_result <<- res
      testthat::expect_identical(chunk_size, 2L)
      stop("fixture reader setup failure")
    },
    .package = "duckdb"
  )
  testthat::expect_false(DBI::dbIsValid(db_result))
  testthat::expect_true(DBI::dbIsValid(db_connection))
  list_reader <- beethoven::parquet_reader(db_connection, batch = 2L)
  withr::defer(beethoven::parquet_close(list_reader))
  testthat::expect_equal(
    nrow(as.data.frame(list_reader$reader$read_next_batch())), 2L
  )
})
# --- Release a partially consumed reader when processing fails ----------------
testthat::test_that("reader cleanup supports an interrupted calculation", {
  list_fixture <- fn_parquet_fixture()
  db_connection <- beethoven::parquet_connect(list_fixture$files)
  withr::defer(beethoven::parquet_close(db_connection))
  list_reader <- beethoven::parquet_reader(db_connection, batch = 2L)
  fn_process <- function() {
    on.exit(beethoven::parquet_close(list_reader), add = TRUE)
    testthat::expect_equal(
      nrow(as.data.frame(list_reader$reader$read_next_batch())), 2L
    )
    stop("fixture processing error")
  }
  testthat::expect_error(fn_process(), "fixture processing error")
  testthat::expect_false(DBI::dbIsValid(list_reader$result))
  testthat::expect_false(DBI::dbIsValid(db_connection))
})
# --- Reject missing or unreadable inputs without creating an output dataset ---
testthat::test_that("invalid Parquet inputs fail during connection setup", {
  list_fixture <- fn_parquet_fixture()
  testthat::expect_error(beethoven::parquet_connect(character()))
  testthat::expect_error(beethoven::parquet_connect(NA_character_))
  testthat::expect_error(beethoven::parquet_connect(
    file.path(list_fixture$directory, "absent.parquet")
  ))
  chr_empty <- file.path(list_fixture$directory, "empty")
  dir.create(chr_empty)
  testthat::expect_error(beethoven::parquet_connect(chr_empty))
  chr_invalid <- file.path(list_fixture$directory, "invalid.parquet")
  writeLines("invalid Parquet", chr_invalid)
  testthat::expect_error(beethoven::parquet_connect(chr_invalid))
})
