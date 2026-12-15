################################################################################
# Coverage planning uses only small metadata records and temporary output files.
# ------------------------------------------------------------------------------
# Define the site and year request shared by the planner tests.
fn_plan_request <- function() {
  list(
    source = "nlcd",
    sites = data.frame(
      site_id = sprintf("site_%02d", 1:52),
      longitude = seq(-100, -99, length.out = 52),
      latitude = 40
    ),
    time = 2018:2019,
    settings = list(radius = 1000L, crs = "EPSG:4326")
  )
}
# ------------------------------------------------------------------------------
# Backfill added sites and calculate all sites in the added year.
testthat::test_that("extensions calculate only missing sites and years", {
  list_request <- fn_plan_request()
  list_previous <- list_request
  list_previous$sites <- list_request$sites[1:50, ]
  list_previous$time <- 2018L
  chr_output <- withr::local_tempfile()
  saveRDS(NULL, chr_output)
  list_records <- list(list(
    request = list_previous,
    paths = chr_output,
    complete = TRUE
  ))

  list_result <- beethoven::plan(list_request, list_records)
  testthat::expect_equal(
    list_result$summary,
    c(requested = 104, reused = 50, missing = 54)
  )
  testthat::expect_length(list_result$missing, 2L)
  testthat::expect_identical(list_result$missing[[1]]$time, 2018L)
  testthat::expect_identical(
    list_result$missing[[1]]$sites$site_id,
    c("site_51", "site_52")
  )
  testthat::expect_identical(
    list_result$missing[[2]]$sites$site_id,
    list_request$sites$site_id
  )
  testthat::expect_identical(list_result$reuse[[1]]$paths, chr_output)
  testthat::expect_equal(nrow(list_result$invalid), 0L)

  list_records[[1]]$request <- list_request
  testthat::expect_length(
    beethoven::plan(list_request, list_records)$missing, 0L
  )
  list_request$sites <- list_request$sites[52:1, ]
  list_request$time <- 2019:2018
  testthat::expect_identical(
    beethoven::plan(list_request, list_records),
    beethoven::plan(fn_plan_request(), list_records)
  )
})
# ------------------------------------------------------------------------------
# Invalidate moved sites and changed calculation settings.
testthat::test_that("location changes invalidate only affected sites", {
  list_request <- fn_plan_request()
  chr_output <- withr::local_tempfile()
  saveRDS(NULL, chr_output)
  list_records <- list(list(
    request = list_request,
    paths = chr_output,
    complete = TRUE
  ))
  list_request$sites$longitude[1] <- -101
  list_result <- beethoven::plan(list_request, list_records)
  testthat::expect_equal(
    list_result$summary,
    c(requested = 104, reused = 102, missing = 2)
  )
  testthat::expect_true(all(vapply(
    list_result$missing,
    function(list_task) {
      identical(list_task$sites$site_id, "site_01")
    },
    logical(1)
  )))

  list_request$settings$radius <- 5000L
  list_result <- beethoven::plan(list_request, list_records)
  testthat::expect_equal(unname(list_result$summary["missing"]), 104)
  testthat::expect_match(list_result$invalid$reason, "settings")
})
# ------------------------------------------------------------------------------
# Track variables separately for static coverage.
testthat::test_that("variables and static coverage are independent", {
  list_request <- fn_plan_request()
  list_request$time <- NULL
  list_request$variables <- c("A", "B")
  list_previous <- list_request
  list_previous$variables <- "A"
  chr_output <- withr::local_tempfile()
  saveRDS(NULL, chr_output)
  list_records <- list(list(
    request = list_previous,
    paths = chr_output,
    complete = TRUE
  ))
  list_result <- beethoven::plan(list_request, list_records)
  testthat::expect_equal(
    list_result$summary,
    c(requested = 104, reused = 52, missing = 52)
  )
  testthat::expect_length(list_result$missing, 1L)
  testthat::expect_null(list_result$missing[[1]]$time)
  testthat::expect_identical(list_result$missing[[1]]$variables, "B")
})
# ------------------------------------------------------------------------------
# Require completed records and every referenced output file.
testthat::test_that("only complete records with existing files are reused", {
  list_request <- fn_plan_request()
  chr_output <- withr::local_tempfile()
  saveRDS(NULL, chr_output)
  list_record <- list(
    request = list_request,
    paths = chr_output,
    complete = FALSE
  )
  testthat::expect_equal(
    unname(beethoven::plan(list_request, list(list_record))$summary["reused"]),
    0
  )
  list_record$complete <- TRUE
  list_record$paths <- c(chr_output, tempfile())
  list_result <- beethoven::plan(list_request, list(list_record))
  testthat::expect_equal(unname(list_result$summary["reused"]), 0)
  testthat::expect_match(list_result$invalid$reason, "Missing output")
  list_record$paths <- dirname(chr_output)
  testthat::expect_equal(
    unname(beethoven::plan(list_request, list(list_record))$summary["reused"]),
    0
  )
})
# ------------------------------------------------------------------------------
# Read completion metadata and report corrupt records.
testthat::test_that(
  "directory records are read without trusting Parquet names",
  {
    list_request <- fn_plan_request()
    chr_directory <- withr::local_tempdir()
    chr_output <- file.path(chr_directory, "nlcd_20180101_20181231.parquet")
    saveRDS(NULL, chr_output)
    testthat::expect_equal(
      unname(beethoven::plan(list_request, chr_directory)$summary["reused"]),
      0
    )
    list_record <- list(
      request = list_request,
      paths = chr_output,
      complete = TRUE
    )
    qs2::qs_save(list_record, file.path(chr_directory, "coverage_001.qs"))
    testthat::expect_length(
      beethoven::plan(list_request, chr_directory)$missing, 0L
    )
    writeLines(
      "incomplete metadata",
      file.path(chr_directory, "coverage_002.qs")
    )
    list_result <- beethoven::plan(list_request, chr_directory)
    testthat::expect_length(list_result$missing, 0L)
    testthat::expect_equal(nrow(list_result$invalid), 1L)
    testthat::expect_equal(
      unname(beethoven::plan(list_request, tempfile())$summary["missing"]),
      104
    )
  }
)
# ------------------------------------------------------------------------------
# Reject overlapping records and find gaps between completed years.
testthat::test_that(
  "overlaps are rejected and gaps within old periods are planned",
  {
    list_request <- fn_plan_request()
    chr_output <- withr::local_tempfile()
    saveRDS(NULL, chr_output)
    list_record <- list(
      request = list_request,
      paths = chr_output,
      complete = TRUE
    )
    testthat::expect_error(
      beethoven::plan(list_request, list(list_record, list_record)),
      "Overlapping"
    )

    list_request$time <- 2018:2020
    list_record$request$time <- c(2018L, 2020L)
    list_result <- beethoven::plan(list_request, list(list_record))
    testthat::expect_length(list_result$missing, 1L)
    testthat::expect_identical(list_result$missing[[1]]$time, 2019L)
    testthat::expect_equal(nrow(list_result$missing[[1]]$sites), 52L)
  }
)
# ------------------------------------------------------------------------------
# Compare sf geometries and preserve spatial task inputs.
testthat::test_that(
  "sf locations compare geometries and preserve spatial tasks",
  {
    list_request <- fn_plan_request()
    list_request$sites <- sf::st_as_sf(
      list_request$sites,
      coords = c("longitude", "latitude"),
      crs = 4326
    )
    chr_output <- withr::local_tempfile()
    saveRDS(NULL, chr_output)
    list_record <- list(
      request = list_request,
      paths = chr_output,
      complete = TRUE
    )
    testthat::expect_length(
      beethoven::plan(list_request, list(list_record))$missing, 0L
    )
    sf::st_geometry(list_request$sites)[1] <- sf::st_sfc(
      sf::st_point(c(-101, 40)),
      crs = 4326
    )
    list_result <- beethoven::plan(list_request, list(list_record))
    testthat::expect_equal(unname(list_result$summary["missing"]), 2)
    testthat::expect_s3_class(list_result$missing[[1]]$sites, "sf")
  }
)
# ------------------------------------------------------------------------------
# Reject malformed requests and allow an empty site set.
testthat::test_that(
  "invalid requests fail before planning and empty sites do no work",
  {
    list_request <- fn_plan_request()
    list_request$sites$site_id[2] <- list_request$sites$site_id[1]
    testthat::expect_error(beethoven::plan(list_request), "duplicated")
    list_request <- fn_plan_request()
    list_request$time <- "invalid-year"
    testthat::expect_error(beethoven::plan(list_request), "pattern")
    list_request$time <- 2018.5
    testthat::expect_error(beethoven::plan(list_request), "integer years")
    list_request$time <- integer()
    testthat::expect_error(beethoven::plan(list_request), "integer years")
    list_request <- fn_plan_request()
    list_request$year <- 2018L
    testthat::expect_error(beethoven::plan(list_request), "subset")
    list_request <- fn_plan_request()
    list_request$sites <- list_request$sites[FALSE, ]
    list_result <- beethoven::plan(list_request)
    testthat::expect_length(list_result$missing, 0L)
    testthat::expect_equal(
      list_result$summary,
      c(requested = 0, reused = 0, missing = 0)
    )
  }
)
# ------------------------------------------------------------------------------
# Combine disjoint site records when no settings are supplied.
testthat::test_that("disjoint records combine without requiring settings", {
  list_request <- fn_plan_request()
  list_request$settings <- NULL
  chr_output <- withr::local_tempfile()
  saveRDS(NULL, chr_output)
  list_first <- list_second <- list(
    request = list_request,
    paths = chr_output,
    complete = TRUE
  )
  list_first$request$sites <- list_request$sites[1:50, ]
  list_second$request$sites <- list_request$sites[51:52, ]
  list_result <- beethoven::plan(list_request, list(list_first, list_second))
  testthat::expect_length(list_result$missing, 0L)
  testthat::expect_equal(
    list_result$summary,
    c(requested = 104, reused = 104, missing = 0)
  )
})
