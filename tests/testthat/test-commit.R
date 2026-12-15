################################################################################
# Validate completed calculations and preserve reusable completion records.
# ------------------------------------------------------------------------------
# Round-trip hourly, daily, annual, and static data through completion records.
testthat::test_that("saved records support all four temporal resolutions", {
  chr_directory <- withr::local_tempdir()
  list_times <- list(
    hourly = as.POSIXct(
      c("2018-01-01 00:00:00", "2018-01-01 01:00:00"),
      tz = "UTC"
    ),
    daily = as.Date(c("2018-01-01", "2018-01-02")),
    annual = 2018:2019,
    static = NULL
  )
  for (chr_grain in names(list_times)) {
    list_request <- fn_record_request(list_times[[chr_grain]])
    chr_data <- fn_record_write(
      list_request,
      file.path(chr_directory, paste0(chr_grain, ".parquet"))
    )
    chr_record <- beethoven::commit(
      list_request, chr_data, file.path(chr_directory, chr_grain)
    )
    testthat::expect_length(
      beethoven::plan(list_request, chr_record)$missing, 0L
    )
    testthat::expect_identical(
      beethoven::manifest(list_request, chr_record),
      normalizePath(chr_data)
    )
  }
})
# ------------------------------------------------------------------------------
# Preserve a valid record when repeating a commit or rejecting a replacement.
testthat::test_that("repeated and failed commits preserve valid records", {
  chr_directory <- withr::local_tempdir()
  list_request <- fn_record_request()
  chr_data <- fn_record_write(
    list_request, file.path(chr_directory, "data.parquet")
  )
  chr_record <- beethoven::commit(
    list_request, chr_data, file.path(chr_directory, "coverage")
  )
  Sys.setFileTime(chr_record, Sys.time() - 60)
  dbl_mtime <- as.numeric(file.info(chr_record)$mtime)
  testthat::expect_identical(
    beethoven::commit(list_request, chr_data, dirname(chr_record)),
    chr_record
  )
  testthat::expect_identical(as.numeric(file.info(chr_record)$mtime), dbl_mtime)
  list_before <- qs2::qs_read(chr_record)
  list_partial <- list_request
  list_partial$sites <- list_partial$sites[1, , drop = FALSE]
  chr_partial <- fn_record_write(
    list_partial, file.path(chr_directory, "partial.parquet")
  )
  testthat::expect_error(
    beethoven::commit(list_request, chr_partial, dirname(chr_record)),
    "covering every requested"
  )
  testthat::expect_identical(qs2::qs_read(chr_record), list_before)
  testthat::expect_identical(
    list.files(dirname(chr_record)), basename(chr_record)
  )
})
# ------------------------------------------------------------------------------
# Reject incomplete output before creating records or replacing a manifest.
testthat::test_that("incomplete output leaves records and manifests intact", {
  chr_directory <- withr::local_tempdir()
  list_request <- fn_record_request()
  list_partial <- list_request
  list_partial$time <- 2018L
  chr_data <- fn_record_write(
    list_partial, file.path(chr_directory, "partial.parquet")
  )
  chr_records <- file.path(chr_directory, "not-created")
  testthat::expect_error(
    beethoven::commit(list_request, chr_data, chr_records),
    "covering every requested"
  )
  testthat::expect_false(dir.exists(chr_records))
  chr_output <- file.path(chr_directory, "existing.qs")
  qs2::qs_save("previous manifest", chr_output)
  testthat::expect_error(
    beethoven::manifest(
      list_request, beethoven::coverage(chr_data, list_request), chr_output
    ),
    "complete requested coverage"
  )
  testthat::expect_identical(qs2::qs_read(chr_output), "previous manifest")
})
# ------------------------------------------------------------------------------
# Detect changed output files and retain the previously published manifest.
testthat::test_that("changed files invalidate records without publication", {
  chr_directory <- withr::local_tempdir()
  list_request <- fn_record_request()
  chr_data <- fn_record_write(
    list_request, file.path(chr_directory, "data.parquet")
  )
  chr_record <- beethoven::commit(
    list_request, chr_data, file.path(chr_directory, "coverage")
  )
  chr_output <- file.path(chr_directory, "manifest.qs")
  chr_before <- beethoven::manifest(list_request, chr_record, chr_output)
  list_coverage <- beethoven::coverage(chr_data, list_request)
  Sys.setFileTime(chr_data, Sys.time() + 5)
  list_plan <- beethoven::plan(list_request, chr_record)
  testthat::expect_equal(unname(list_plan$summary["reused"]), 0)
  testthat::expect_match(list_plan$invalid$reason, "changed")
  testthat::expect_equal(
    unname(beethoven::plan(list_request, list_coverage)$summary["reused"]), 0
  )
  testthat::expect_error(
    beethoven::manifest(list_request, chr_record, chr_output),
    "complete requested coverage"
  )
  testthat::expect_identical(qs2::qs_read(chr_output), chr_before)
})
