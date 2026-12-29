################################################################################
# Test candidate selection and site counts using small Parquet datasets.
# ------------------------------------------------------------------------------
# Write unequal assessment folds with quoted identifiers.
fn_selection_fixture <- function(df_data = NULL) {
  testthat::skip_if_not_installed("DBI")
  testthat::skip_if_not_installed("duckdb", minimum_version = "2.0.0")
  chr_directory <- withr::local_tempdir(.local_envir = parent.frame())
  if (is.null(df_data)) {
    df_data <- data.frame(
      site_id = rep(c("a", "b", "a", "c"), c(1L, 1L, 4L, 4L)),
      observed = seq_len(10L),
      candidate_001 = seq_len(10L) + c(rep(1, 2L), rep(4, 8L)),
      candidate_002 = seq_len(10L) + c(rep(5, 2L), rep(2, 8L)),
      candidate_003 = seq_len(10L) + 6
    )
    names(df_data)[2L] <- 'Observed "PM"'
    df_data[['site "code"']] <- df_data$site_id
  }
  db_connection <- DBI::dbConnect(
    duckdb::duckdb(shared_home = FALSE), config = list(threads = "1")
  )
  on.exit(DBI::dbDisconnect(db_connection, shutdown = TRUE), add = TRUE)
  chr_files <- file.path(chr_directory, c("small's.parquet", "large.parquet"))
  list_rows <- list(1:2, 3:nrow(df_data))
  for (int_file in seq_along(chr_files)) {
    DBI::dbWriteTable(
      db_connection, "fixture", df_data[list_rows[[int_file]], ],
      overwrite = TRUE
    )
    DBI::dbExecute(db_connection, paste0(
      "COPY fixture TO ",
      DBI::dbQuoteString(db_connection, chr_files[int_file]),
      " (FORMAT PARQUET, COMPRESSION ZSTD)"
    ))
  }
  list(
    files = chr_files, directory = chr_directory, data = df_data,
    params = data.frame(
      max_depth = c(3L, 2L, 4L), eta = c(0.1, 0.2, 0.05),
      row.names = c("first", "second", "third")
    )
  )
}
# ------------------------------------------------------------------------------
# Pool observations rather than averaging unequal fold means.
testthat::test_that("selection uses pooled MAE and preserves parameter rows", {
  list_fixture <- fn_selection_fixture()
  list_best <- beethoven::select_best(
    list_fixture$files, list_fixture$params, 'Observed "PM"', n_obs = 10L
  )
  testthat::expect_named(list_best, c("eval", "params"))
  testthat::expect_equal(list_best$eval$mae, c(3.4, 2.6, 6))
  testthat::expect_equal(list_best$eval$n_obs, rep(10, 3L))
  testthat::expect_identical(list_best$eval$candidate, 1:3)
  testthat::expect_identical(list_best$eval$selected, c(FALSE, TRUE, FALSE))
  testthat::expect_identical(list_best$params, list_fixture$params[2L, ])
  testthat::expect_identical(
    list_best$eval[, names(list_fixture$params)], list_fixture$params
  )
})
# ------------------------------------------------------------------------------
# Break ties in grid order and support a single candidate.
testthat::test_that("ties select the first minimum and single grids work", {
  list_fixture <- fn_selection_fixture()
  df_tied <- list_fixture$data
  df_tied$candidate_003 <- df_tied$candidate_002
  list_tied <- fn_selection_fixture(df_tied)
  list_best <- beethoven::select_best(
    list_tied$directory, list_tied$params, 'Observed "PM"', 10L
  )
  testthat::expect_identical(list_best$eval$selected, c(FALSE, TRUE, FALSE))
  testthat::expect_identical(list_best$params, list_tied$params[2L, ])
  list_single <- beethoven::select_best(
    list_fixture$files, list_fixture$params[1L, ], 'Observed "PM"', 10L
  )
  testthat::expect_identical(list_single$eval$selected, TRUE)
  testthat::expect_identical(list_single$params, list_fixture$params[1L, ])
})
# ------------------------------------------------------------------------------
# Reject incomplete predictions and nonfinite losses.
testthat::test_that("selection requires every expected finite pair", {
  list_fixture <- fn_selection_fixture()
  for (num_expected in c(9, 11)) {
    testthat::expect_error(beethoven::select_best(
      list_fixture$files, list_fixture$params, 'Observed "PM"', num_expected
    ), "n_total")
  }
  for (chr_column in c('Observed "PM"', "candidate_002")) {
    for (num_invalid in c(NA_real_, NaN, Inf, -Inf)) {
      df_invalid <- list_fixture$data
      df_invalid[[chr_column]][1L] <- num_invalid
      list_invalid <- fn_selection_fixture(df_invalid)
      testthat::expect_error(beethoven::select_best(
        list_invalid$files, list_invalid$params, 'Observed "PM"', 10L
      ))
    }
  }
})
# ------------------------------------------------------------------------------
# Keep argument checks limited to the scoring contract.
testthat::test_that("empty grids and invalid scoring arguments fail", {
  list_fixture <- fn_selection_fixture()
  testthat::expect_error(beethoven::select_best(
    list_fixture$files, list_fixture$params[FALSE, ], 'Observed "PM"', 10L
  ), "params")
  testthat::expect_error(beethoven::select_best(
    list_fixture$files, list_fixture$params, character(), 10L
  ), "yvar")
  testthat::expect_error(beethoven::select_best(
    list_fixture$files, list_fixture$params, 'Observed "PM"', 0L
  ), "n_obs")
})
# ------------------------------------------------------------------------------
# Combine site counts across files without collecting predictor rows.
testthat::test_that("site counts combine files and quote identifiers", {
  list_fixture <- fn_selection_fixture()
  df_counts <- beethoven::count_sites(list_fixture$files)
  df_counts <- df_counts[order(df_counts$site_id), ]
  testthat::expect_named(df_counts, c("site_id", "n_obs"))
  testthat::expect_identical(df_counts$site_id, letters[1:3])
  testthat::expect_equal(df_counts$n_obs, c(5, 1, 4))
  df_custom <- beethoven::count_sites(
    c(list_fixture$directory, list_fixture$files), site_id = 'site "code"'
  )
  df_custom <- df_custom[order(df_custom[[1L]]), ]
  testthat::expect_named(df_custom, c('site "code"', "n_obs"))
  testthat::expect_identical(df_custom[[1L]], df_counts$site_id)
  testthat::expect_equal(df_custom$n_obs, df_counts$n_obs)
  testthat::expect_error(
    beethoven::count_sites(list_fixture$files, site_id = character()), "site_id"
  )
})
# ------------------------------------------------------------------------------
# Close connections after successful queries and failed column lookups.
testthat::test_that("both helpers always release their DuckDB connection", {
  list_fixture <- fn_selection_fixture()
  fn_connect <- beethoven::parquet_connect
  db_connection <- NULL
  testthat::local_mocked_bindings(
    parquet_connect = function(input) {
      db_connection <<- fn_connect(input)
      db_connection
    },
    .package = "beethoven"
  )
  beethoven::count_sites(list_fixture$files)
  testthat::expect_false(DBI::dbIsValid(db_connection))
  testthat::expect_error(beethoven::count_sites(list_fixture$files, "missing"))
  testthat::expect_false(DBI::dbIsValid(db_connection))
  beethoven::select_best(
    list_fixture$files, list_fixture$params, 'Observed "PM"', 10L
  )
  testthat::expect_false(DBI::dbIsValid(db_connection))
  testthat::expect_error(beethoven::select_best(
    list_fixture$files, list_fixture$params, "missing", 10L
  ))
  testthat::expect_false(DBI::dbIsValid(db_connection))
  testthat::expect_error(beethoven::select_best(
    list_fixture$files, list_fixture$params, 'Observed "PM"', 9L
  ))
  testthat::expect_false(DBI::dbIsValid(db_connection))
})
