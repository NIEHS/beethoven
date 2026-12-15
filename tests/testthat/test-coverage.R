################################################################################
# Exercise coverage using small Parquet fixtures, with no pipeline execution.
# ------------------------------------------------------------------------------
# Define the site and time request shared by the coverage tests.
fn_coverage_request <- function(vec_time = 2018:2019, chr_variables = "value") {
  list(
    source = "fixture",
    sites = data.frame(
      site_id = c("A", "B"),
      longitude = c(-100, -99),
      latitude = 40
    ),
    time = vec_time,
    variables = chr_variables,
    settings = list(version = "1", crs = "EPSG:4326")
  )
}
# ------------------------------------------------------------------------------
# Verify hourly, daily, annual, and static coverage.
testthat::test_that(
  "all four temporal grains preserve actual completed coverage",
  {
    list_times <- list(
      hourly = as.POSIXct(
        c("2018-01-01 00:00:00", "2018-01-01 01:00:00"),
        tz = "UTC"
      ),
      daily = as.Date(c("2018-01-01", "2018-01-02")),
      annual = 2018:2019,
      static = NULL
    )
    chr_directory <- withr::local_tempdir()
    for (chr_grain in names(list_times)) {
      vec_time <- list_times[[chr_grain]]
      list_request <- fn_coverage_request(vec_time)
      df_data <- data.frame(
        site_id = rep(c("A", "B"), max(1L, length(vec_time))),
        value = NA_real_
      )
      if (!is.null(vec_time)) {
        chr_time_id <- switch(
          chr_grain,
          annual = "year",
          daily = "date",
          hourly = "time"
        )
        df_data[[chr_time_id]] <- rep(vec_time, each = 2L)
      }
      chr_path <- file.path(chr_directory, paste0(chr_grain, ".parquet"))
      arrow::write_parquet(df_data, chr_path)
      list_coverage <- beethoven::coverage(chr_path, list_request)
      list_plan <- beethoven::plan(list_request, list_coverage)
      testthat::expect_s3_class(list_coverage, "beethoven_coverage")
      testthat::expect_identical(list_coverage$request$resolution, chr_grain)
      testthat::expect_length(list_plan$missing, 0L)
      testthat::expect_equal(nrow(list_plan$invalid), 0L)
      testthat::expect_equal(unname(list_plan$summary["reused"]), nrow(df_data))
    }
  }
)
# ------------------------------------------------------------------------------
# Preserve gaps in the observed site-period combinations.
testthat::test_that(
  "incomplete site-period grids do not become Cartesian coverage",
  {
    list_request <- fn_coverage_request(as.Date(c("2018-01-01", "2018-01-02")))
    chr_path <- withr::local_tempfile(fileext = ".parquet")
    arrow::write_parquet(
      data.frame(
        site_id = c("A", "B", "A"),
        date = list_request$time[c(1, 1, 2)],
        value = 1
      ),
      chr_path
    )
    list_plan <- beethoven::plan(
      list_request, beethoven::coverage(chr_path, list_request)
    )
    testthat::expect_equal(
      list_plan$summary,
      c(requested = 4, reused = 3, missing = 1)
    )
    testthat::expect_identical(list_plan$missing[[1]]$sites$site_id, "B")
    testthat::expect_identical(
      list_plan$missing[[1]]$time,
      as.Date("2018-01-02")
    )
    testthat::expect_true(all(vapply(
      list_plan$reuse,
      function(list_record) {
        is.integer(list_record$sites) && all(list_record$sites %in% 1:2)
      },
      logical(1)
    )))
    testthat::expect_identical(list_plan$request$sites$site_id, c("A", "B"))
  }
)
# ------------------------------------------------------------------------------
# Expand manifests and dataset parts without counting paths twice.
testthat::test_that(
  "manifests, dataset parts, and repeated paths are supported",
  {
    list_request <- fn_coverage_request()
    chr_directory <- withr::local_tempdir()
    chr_parts <- file.path(chr_directory, "dataset.parquet")
    dir.create(chr_parts)
    for (chr_site in c("A", "B")) {
      arrow::write_parquet(
        data.frame(site_id = chr_site, year = 2018:2019, value = 1),
        file.path(chr_parts, paste0(chr_site, ".parquet"))
      )
    }
    chr_manifest <- file.path(chr_directory, "manifest.qs")
    qs2::qs_save(
      list(
        first = list(chr_parts),
        repeat_path = file.path(chr_parts, "A.parquet")
      ),
      chr_manifest
    )
    list_coverage <- beethoven::coverage(chr_manifest, list_request)
    list_plan <- beethoven::plan(list_request, list_coverage)
    testthat::expect_length(list_coverage$records, 2L)
    testthat::expect_equal(
      list_plan$summary,
      c(requested = 4, reused = 4, missing = 0)
    )
    testthat::expect_equal(nrow(list_plan$invalid), 0L)
  }
)
# ------------------------------------------------------------------------------
# Track variables available in separate file schemas.
testthat::test_that("variable schemas preserve partial coverage across files", {
  list_request <- fn_coverage_request(NULL, c("first", "second"))
  chr_directory <- withr::local_tempdir()
  chr_first <- file.path(chr_directory, "first.parquet")
  chr_second <- file.path(chr_directory, "second.parquet")
  arrow::write_parquet(data.frame(site_id = c("A", "B"), first = 1), chr_first)
  arrow::write_parquet(
    data.frame(site_id = c("A", "B"), second = 1),
    chr_second
  )
  list_partial <- beethoven::plan(
    list_request, beethoven::coverage(chr_first, list_request)
  )
  testthat::expect_identical(list_partial$missing[[1]]$variables, "second")
  testthat::expect_equal(unname(list_partial$summary["reused"]), 2)
  list_complete <- beethoven::plan(
    list_request,
    beethoven::coverage(c(chr_first, chr_second), list_request)
  )
  testthat::expect_length(list_complete$missing, 0L)
  testthat::expect_equal(unname(list_complete$summary["reused"]), 4)
})
# ------------------------------------------------------------------------------
# Normalize UTC hours and enforce task batch limits.
testthat::test_that("hour buckets, time zones, and task limits work together", {
  list_request <- fn_coverage_request(seq(
    as.POSIXct("2018-01-01 00:00:00", tz = "UTC"),
    by = "hour",
    length.out = 4L
  ))
  chr_path <- withr::local_tempfile(fileext = ".parquet")
  arrow::write_parquet(
    data.frame(
      site_id = c("A", "B"),
      time = rep(list_request$time[1] + 1800, 2),
      value = 1
    ),
    chr_path
  )
  list_plan <- beethoven::plan(
    list_request, beethoven::coverage(chr_path, list_request), batch = 2L
  )
  testthat::expect_equal(
    list_plan$summary,
    c(requested = 8, reused = 2, missing = 6)
  )
  testthat::expect_equal(
    vapply(
      list_plan$missing,
      function(list_task) length(list_task$time),
      integer(1)
    ),
    c(2L, 1L)
  )
  testthat::expect_s3_class(list_plan$missing[[1]]$time, "POSIXct")
  list_local <- list_request
  attr(list_local$time, "tzone") <- "America/New_York"
  testthat::expect_true(identical(
    beethoven:::plan_normalize(list_local)$request$time,
    beethoven:::plan_normalize(list_request)$request$time
  ))
  list_iso <- list_request
  list_iso$time <- format(list_request$time, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  testthat::expect_true(identical(
    beethoven:::plan_normalize(list_iso)$request$time,
    beethoven:::plan_normalize(list_request)$request$time
  ))
  testthat::expect_identical(
    attr(beethoven:::plan_normalize(list_iso)$request$time, "tzone"),
    "UTC"
  )
})
# ------------------------------------------------------------------------------
# Require filters when extra dimensions produce duplicate keys.
testthat::test_that(
  "extra dimensions require filters and duplicate keys are rejected",
  {
    list_request <- fn_coverage_request(2018L)
    chr_path <- withr::local_tempfile(fileext = ".parquet")
    arrow::write_parquet(
      data.frame(
        site_id = rep(c("A", "B"), 2),
        year = 2018L,
        level = rep(c("surface", "upper"), each = 2),
        value = 1
      ),
      chr_path
    )
    list_coverage <- beethoven::coverage(chr_path, list_request)
    testthat::expect_length(list_coverage$records, 0L)
    testthat::expect_match(list_coverage$invalid$reason, "unique site/period")
    list_request$settings$filters <- list(level = "surface")
    list_plan <- beethoven::plan(
      list_request, beethoven::coverage(chr_path, list_request)
    )
    testthat::expect_length(list_plan$missing, 0L)
    testthat::expect_equal(unname(list_plan$summary["reused"]), 2)
  }
)
# ------------------------------------------------------------------------------
# Exclude corrupt files, missing paths, and invalid temporal keys.
testthat::test_that(
  "invalid or missing files do not establish completed work",
  {
    list_request <- fn_coverage_request()
    chr_directory <- withr::local_tempdir()
    chr_corrupt <- file.path(chr_directory, "corrupt.parquet")
    writeLines("not parquet", chr_corrupt)
    chr_bad_time <- file.path(chr_directory, "bad-time.parquet")
    arrow::write_parquet(
      data.frame(site_id = "A", year = NA_integer_, value = 1),
      chr_bad_time
    )
    list_coverage <- beethoven::coverage(
      c(chr_corrupt, chr_bad_time, file.path(chr_directory, "missing.parquet")),
      list_request
    )
    list_plan <- beethoven::plan(list_request, list_coverage)
    testthat::expect_length(list_coverage$records, 0L)
    testthat::expect_equal(nrow(list_plan$invalid), 3L)
    testthat::expect_equal(
      list_plan$summary,
      c(requested = 4, reused = 0, missing = 4)
    )
    list_empty <- beethoven::coverage(character(), list_request)
    testthat::expect_length(list_empty$records, 0L)
  }
)
# ------------------------------------------------------------------------------
# Compare saved locations and versions independently of output keys.
testthat::test_that("provenance is compared independently from observed keys", {
  list_previous <- fn_coverage_request(2018L)
  chr_path <- withr::local_tempfile(fileext = ".parquet")
  arrow::write_parquet(
    data.frame(site_id = c("A", "B"), year = 2018L, value = 1),
    chr_path
  )
  list_coverage <- beethoven::coverage(chr_path, list_previous)
  list_request <- list_previous
  list_request$sites$longitude[1] <- -101
  list_plan <- beethoven::plan(list_request, list_coverage)
  testthat::expect_equal(
    list_plan$summary,
    c(requested = 2, reused = 1, missing = 1)
  )
  testthat::expect_identical(list_plan$missing[[1]]$sites$site_id, "A")
  list_request$settings$version <- "2"
  list_plan <- beethoven::plan(list_request, list_coverage)
  testthat::expect_equal(unname(list_plan$summary["reused"]), 0)
  testthat::expect_match(list_plan$invalid$reason, "settings")
})
# ------------------------------------------------------------------------------
# Preserve temporal grains and reject invalid dates and hours.
testthat::test_that(
  "temporal grains stay distinct and invalid dates are rejected",
  {
    list_daily <- fn_coverage_request(as.Date("2018-01-01"))
    testthat::expect_identical(
      beethoven::plan(list_daily)$missing[[1]]$time,
      as.Date("2018-01-01")
    )
    list_daily$time <- "2018-01-01T23:30:00Z"
    list_daily$resolution <- "daily"
    testthat::expect_identical(
      beethoven::plan(list_daily)$missing[[1]]$time,
      as.Date("2018-01-01")
    )
    list_daily$time <- "2018-02-30"
    testthat::expect_error(beethoven::plan(list_daily))
    list_daily$time <- "2018-01-01T25:00:00Z"
    testthat::expect_error(beethoven::plan(list_daily))
    list_daily$time <- NULL
    list_daily$resolution <- "hourly"
    testthat::expect_error(beethoven::plan(list_daily))
  }
)
# ------------------------------------------------------------------------------
# Read custom key columns and filenames containing quotes.
testthat::test_that(
  "custom key names and quoted paths work with hourly strings",
  {
    list_request <- fn_coverage_request("2018-01-01T00:00:00Z")
    chr_directory <- withr::local_tempdir()
    chr_path <- file.path(chr_directory, "quoted'file.parquet")
    arrow::write_parquet(
      data.frame(
        monitor = c("A", "B"),
        timestamp = "2018-01-01 00:30:00",
        value = 1
      ),
      chr_path
    )
    list_plan <- beethoven::plan(
      list_request,
      beethoven::coverage(
        chr_path,
        list_request,
        site_id = "monitor",
        time_id = "timestamp"
      )
    )
    testthat::expect_length(list_plan$missing, 0L)
    testthat::expect_equal(unname(list_plan$summary["reused"]), 2)
  }
)
# ------------------------------------------------------------------------------
# Read annual keys stored in dataset partition directories.
testthat::test_that(
  "partitioned datasets recover annual keys from partition names",
  {
    list_request <- fn_coverage_request(2018L)
    chr_directory <- withr::local_tempdir()
    chr_partition <- file.path(chr_directory, "year=2018")
    dir.create(chr_partition)
    arrow::write_parquet(
      data.frame(site_id = c("A", "B"), value = 1),
      file.path(chr_partition, "part.parquet")
    )
    list_plan <- beethoven::plan(
      list_request, beethoven::coverage(chr_directory, list_request)
    )
    testthat::expect_length(list_plan$missing, 0L)
    testthat::expect_equal(nrow(list_plan$invalid), 0L)
  }
)
