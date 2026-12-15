################################################################################
# Validate and publish manifests from compatible completed calculations.
# ------------------------------------------------------------------------------
# Reuse existing sites, backfill new sites, and publish the extended request.
testthat::test_that("commits and a manifest complete the 50-to-52 extension", {
  chr_directory <- withr::local_tempdir()
  chr_records <- file.path(chr_directory, "coverage")
  list_request <- fn_record_request(int_sites = 52L)
  list_old <- list_request
  list_old$sites <- list_old$sites[1:50, ]
  list_old$time <- 2018L
  chr_old <- fn_record_write(list_old, file.path(chr_directory, "old.parquet"))
  chr_record <- beethoven::commit(list_old, chr_old, chr_records)
  testthat::expect_true(file.exists(chr_record))
  list_plan <- beethoven::plan(list_request, chr_records)
  testthat::expect_equal(
    list_plan$summary,
    c(requested = 104, reused = 50, missing = 54)
  )
  testthat::expect_length(list_plan$missing, 2L)
  for (int_i in seq_along(list_plan$missing)) {
    list_task <- list_plan$missing[[int_i]]
    chr_new <- fn_record_write(
      list_task,
      file.path(chr_directory, paste0("new-", int_i, ".parquet"))
    )
    beethoven::commit(list_task, chr_new, chr_records)
  }
  chr_output <- file.path(chr_directory, "manifest.qs")
  chr_paths <- beethoven::manifest(list_request, chr_records, chr_output)
  testthat::expect_length(chr_paths, 3L)
  testthat::expect_identical(qs2::qs_read(chr_output), chr_paths)
  testthat::expect_length(
    beethoven::plan(list_request, chr_records)$missing, 0L
  )
  testthat::expect_equal(
    beethoven::plan(
      list_request, beethoven::coverage(chr_paths, list_request)
    )$summary,
    c(requested = 104, reused = 104, missing = 0)
  )
})
# ------------------------------------------------------------------------------
# Combine inspected legacy coverage with nested references to new records.
testthat::test_that("existing coverage and new commits can be combined", {
  chr_directory <- withr::local_tempdir()
  list_request <- fn_record_request()
  list_old <- list_request
  list_old$time <- 2018L
  chr_old <- fn_record_write(list_old, file.path(chr_directory, "old.parquet"))
  list_existing <- beethoven::coverage(chr_old, list_old)
  list_new <- list_request
  list_new$time <- 2019L
  chr_new <- fn_record_write(list_new, file.path(chr_directory, "new.parquet"))
  chr_record <- beethoven::commit(
    list_new, chr_new, file.path(chr_directory, "coverage")
  )
  list_input <- list(list_existing, list(chr_record, chr_record))
  testthat::expect_length(beethoven::plan(list_request, list_input)$missing, 0L)
  testthat::expect_setequal(
    beethoven::manifest(list_request, list_input),
    normalizePath(c(chr_old, chr_new))
  )
  testthat::expect_equal(
    beethoven::plan(list_request, character())$summary,
    c(requested = 4, reused = 0, missing = 4)
  )
})
# ------------------------------------------------------------------------------
# Require source-side filtering when an old file retains a moved site's row.
testthat::test_that("manifests reject stale rows in otherwise reusable files", {
  chr_directory <- withr::local_tempdir()
  chr_records <- file.path(chr_directory, "coverage")
  list_old <- fn_record_request(2018L)
  chr_old <- fn_record_write(list_old, file.path(chr_directory, "old.parquet"))
  beethoven::commit(list_old, chr_old, chr_records)
  list_request <- list_old
  list_request$sites$longitude[1] <- -101
  list_new <- list_request
  list_new$sites <- list_new$sites[1, , drop = FALSE]
  chr_new <- fn_record_write(
    list_new, file.path(chr_directory, "new-location.parquet")
  )
  beethoven::commit(list_new, chr_new, chr_records)
  testthat::expect_length(
    beethoven::plan(list_request, chr_records)$missing, 0L
  )
  chr_output <- file.path(chr_directory, "manifest.qs")
  testthat::expect_error(
    beethoven::manifest(list_request, chr_records, chr_output), "Overlapping"
  )
  testthat::expect_false(file.exists(chr_output))
})
# ------------------------------------------------------------------------------
# Require a source-side join before publishing separate variable files as rows.
testthat::test_that("variable files require a join before a row manifest", {
  chr_directory <- withr::local_tempdir()
  chr_records <- file.path(chr_directory, "coverage")
  list_request <- fn_record_request(NULL, chr_variables = c("first", "second"))
  for (chr_variable in list_request$variables) {
    list_task <- list_request
    list_task$variables <- chr_variable
    df_data <- data.frame(site_id = list_request$sites$site_id)
    df_data[[chr_variable]] <- 1
    chr_data <- file.path(chr_directory, paste0(chr_variable, ".parquet"))
    arrow::write_parquet(df_data, chr_data)
    beethoven::commit(list_task, chr_data, chr_records)
  }
  testthat::expect_length(
    beethoven::plan(list_request, chr_records)$missing, 0L
  )
  testthat::expect_error(
    beethoven::manifest(list_request, chr_records), "Overlapping"
  )
})
# ------------------------------------------------------------------------------
# Recheck actual columns even when legacy metadata claims complete coverage.
testthat::test_that("legacy metadata cannot hide missing output columns", {
  chr_directory <- withr::local_tempdir()
  list_request <- fn_record_request(2018L)
  chr_data <- file.path(chr_directory, "wrong-column.parquet")
  arrow::write_parquet(
    data.frame(site_id = list_request$sites$site_id, year = 2018L, wrong = 1),
    chr_data
  )
  list_record <- list(request = list_request, paths = chr_data, complete = TRUE)
  testthat::expect_length(
    beethoven::plan(list_request, list(list_record))$missing, 0L
  )
  testthat::expect_error(
    beethoven::manifest(list_request, list(list_record)), "actual output rows"
  )
})
# ------------------------------------------------------------------------------
# Select the compatible version when older completion records remain present.
testthat::test_that("incompatible old records do not block a new version", {
  chr_directory <- withr::local_tempdir()
  chr_records <- file.path(chr_directory, "coverage")
  list_old <- fn_record_request(2018L)
  chr_old <- fn_record_write(list_old, file.path(chr_directory, "old.parquet"))
  beethoven::commit(list_old, chr_old, chr_records)
  list_request <- list_old
  list_request$settings$version <- "2"
  chr_new <- fn_record_write(
    list_request, file.path(chr_directory, "new.parquet")
  )
  beethoven::commit(list_request, chr_new, chr_records)
  testthat::expect_identical(
    beethoven::manifest(list_request, chr_records), normalizePath(chr_new)
  )
})
# ------------------------------------------------------------------------------
# Support custom key columns and publish an empty manifest for zero sites.
testthat::test_that("custom key names and zero-site manifests are handled", {
  chr_directory <- withr::local_tempdir()
  list_request <- fn_record_request(as.Date("2018-01-01"))
  chr_data <- file.path(chr_directory, "custom.parquet")
  arrow::write_parquet(
    data.frame(
      monitor = list_request$sites$site_id,
      stamp = as.Date("2018-01-01"),
      value = 1
    ),
    chr_data
  )
  chr_record <- beethoven::commit(
    list_request, chr_data, file.path(chr_directory, "coverage"),
    site_id = "monitor", time_id = "stamp"
  )
  testthat::expect_identical(
    beethoven::manifest(
      list_request, chr_record,
      site_id = "monitor", time_id = "stamp"
    ),
    normalizePath(chr_data)
  )
  list_empty <- list_request
  list_empty$sites <- list_empty$sites[FALSE, ]
  chr_output <- file.path(chr_directory, "empty.qs")
  testthat::expect_identical(
    beethoven::manifest(list_empty, NULL, chr_output), character()
  )
  testthat::expect_identical(qs2::qs_read(chr_output), character())
  testthat::expect_error(
    beethoven::commit(
      list_empty, chr_data, file.path(chr_directory, "empty-coverage")
    )
  )
})
# ------------------------------------------------------------------------------
# Prevent extra dimension rows from leaking through a filtered request.
testthat::test_that("unfiltered duplicates cannot leak into a manifest", {
  chr_directory <- withr::local_tempdir()
  list_request <- fn_record_request(2018L)
  list_request$settings$filters <- list(level = "surface")
  chr_data <- file.path(chr_directory, "levels.parquet")
  arrow::write_parquet(
    data.frame(
      site_id = rep(list_request$sites$site_id, 2),
      year = 2018L,
      level = rep(c("surface", "upper"), each = 2),
      value = 1
    ),
    chr_data
  )
  chr_record <- beethoven::commit(
    list_request, chr_data, file.path(chr_directory, "coverage")
  )
  testthat::expect_length(beethoven::plan(list_request, chr_record)$missing, 0L)
  testthat::expect_error(
    beethoven::manifest(list_request, chr_record), "non-overlapping output rows"
  )
})
