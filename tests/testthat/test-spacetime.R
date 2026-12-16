################################################################################
# Unit and integration tests for spacetime covariate functions.
# Primary files: R/spacetime.R

################################################################################
testthat::test_that("calculate_spacetime", {
  for (package in c("sf", "DBI", "duckdb", "withr")) {
    testthat::skip_if_not_installed(package)
  }

  # ----------------------------------------------------------------------------
  # Define two points and a small calendar with a fixed trend reference.
  directory <- withr::local_tempdir()
  locs <- sf::st_as_sf(
    data.frame(
      site_id = c("A", "B"),
      lon = c(-96, -84),
      lat = c(37.5, 33)
    ),
    coords = c("lon", "lat"),
    crs = 4326
  )
  dates <- as.Date(c("2024-01-01", "2024-01-03"))
  trend <- as.Date(c("2024-01-01", "2024-01-05"))
  output <- file.path(directory, "features", "spacetime.parquet")

  connection <- DBI::dbConnect(
    duckdb::duckdb(shared_home = FALSE),
    dbdir = ":memory:"
  )
  withr::defer(DBI::dbDisconnect(connection, shutdown = TRUE))
  read_output <- function(path) {
    DBI::dbGetQuery(
      connection,
      paste0(
        "SELECT * FROM read_parquet(",
        DBI::dbQuoteString(connection, path),
        ") ORDER BY site_id, time"
      )
    )
  }

  # ----------------------------------------------------------------------------
  # Write every supplied site/date/hour combination and 61 numeric features.
  path <- beethoven::calculate_spacetime(
    locs,
    dates,
    output,
    trend,
    hour = c(0, 6)
  )
  testthat::expect_true(file.exists(output))
  testthat::expect_identical(path, normalizePath(output, mustWork = TRUE))
  result <- read_output(path)

  testthat::expect_equal(dim(result), c(8L, 63L))
  testthat::expect_equal(anyDuplicated(result[c("site_id", "time")]), 0L)
  testthat::expect_equal(result$site_id, rep(c("A", "B"), each = 4L))
  testthat::expect_equal(
    format(result$time, "%Y-%m-%d %H:%M:%S", tz = "UTC"),
    rep(
      c(
        "2024-01-01 00:00:00",
        "2024-01-01 06:00:00",
        "2024-01-03 00:00:00",
        "2024-01-03 06:00:00"
      ),
      2L
    )
  )
  features <- result[setdiff(names(result), c("site_id", "time"))]
  testthat::expect_true(all(vapply(features, is.numeric, logical(1))))
  testthat::expect_true(all(is.finite(as.matrix(features))))

  # ----------------------------------------------------------------------------
  # Check coordinates, a quarter-day cycle, and the four-day trend scale.
  testthat::expect_equal(result$sp_lon, rep(c(-96, -84), each = 4L))
  testthat::expect_equal(result$sp_lat, rep(c(37.5, 33), each = 4L))
  testthat::expect_equal(
    result$tm_diurnal_sin_1,
    rep(c(0, 1), 4L),
    tolerance = 1e-10
  )
  testthat::expect_equal(
    result$tm_diurnal_cos_1,
    rep(c(1, 0), 4L),
    tolerance = 1e-10
  )
  testthat::expect_equal(
    result$tm_trend_linear,
    rep(c(-1, -0.875, 0, 0.125), 2L)
  )

  # ----------------------------------------------------------------------------
  # Preserve factor ID labels rather than their underlying integer codes.
  factor_locs <- locs
  factor_locs$site_id <- factor(c("A", "B"), levels = c("B", "A"))
  factor_path <- beethoven::calculate_spacetime(
    factor_locs,
    dates,
    file.path(directory, "factor_ids.parquet"),
    trend,
    hour = c(0, 6)
  )
  testthat::expect_identical(read_output(factor_path)$site_id, result$site_id)

  # ----------------------------------------------------------------------------
  # Use centroids for polygons and multipolygons in a projected CRS.
  # Both squares have a known centroid at longitude 0, latitude 0.
  ring <- matrix(
    c(-1000, -1000, 1000, -1000, 1000, 1000, -1000, 1000, -1000, -1000),
    ncol = 2,
    byrow = TRUE
  )
  polygon_locs <- sf::st_sf(
    site_id = c("A", "B"),
    geometry = sf::st_sfc(
      sf::st_polygon(list(ring)),
      sf::st_multipolygon(list(list(ring))),
      crs = 3857
    )
  )
  polygon_path <- beethoven::calculate_spacetime(
    polygon_locs,
    dates[1],
    file.path(directory, "centroids.parquet"),
    trend,
    hour = 0
  )
  polygon_result <- read_output(polygon_path)
  testthat::expect_identical(polygon_result$site_id, c("A", "B"))
  testthat::expect_equal(polygon_result$sp_lon, c(0, 0), tolerance = 1e-10)
  testthat::expect_equal(polygon_result$sp_lat, c(0, 0), tolerance = 1e-10)

  # ----------------------------------------------------------------------------
  # A separate date batch must retain the same features and trend reference.
  batch_path <- beethoven::calculate_spacetime(
    locs,
    dates[2],
    file.path(directory, "batch.parquet"),
    trend,
    hour = c("0000", "06:00")
  )
  expected <- result[as.Date(result$time, tz = "UTC") == dates[2], ]
  rownames(expected) <- NULL
  testthat::expect_equal(read_output(batch_path), expected, tolerance = 1e-10)

  # ----------------------------------------------------------------------------
  # Protect existing output unless overwrite is explicitly enabled.
  testthat::expect_error(beethoven::calculate_spacetime(
    locs,
    dates,
    output,
    trend,
    hour = c(0, 6)
  ))
  beethoven::calculate_spacetime(
    locs,
    dates[1],
    output,
    trend,
    hour = 0,
    overwrite = TRUE
  )
  testthat::expect_equal(nrow(read_output(output)), 2L)

  # ----------------------------------------------------------------------------
  # Reject duplicate site IDs and hours that would duplicate output keys.
  invalid_output <- file.path(directory, "invalid.parquet")
  duplicate_locs <- locs
  duplicate_locs$site_id <- c("A", "A")
  testthat::expect_error(beethoven::calculate_spacetime(
    duplicate_locs,
    dates,
    invalid_output,
    trend,
    hour = 0
  ))
  testthat::expect_error(beethoven::calculate_spacetime(
    locs,
    dates,
    invalid_output,
    trend,
    hour = c(0, 0)
  ))
})

################################################################################
testthat::test_that("spacetime_dates", {
  # ----------------------------------------------------------------------------
  # Accept Date objects and supported character formats, including leap day.
  expected <- as.Date(c("2024-01-01", "2024-02-29"))
  testthat::expect_identical(
    beethoven:::spacetime_dates(expected, "date"),
    expected
  )
  testthat::expect_identical(
    beethoven:::spacetime_dates(as.character(expected), "date"),
    expected
  )
  testthat::expect_identical(
    beethoven:::spacetime_dates(c("20240101", "20240229"), "date"),
    expected
  )

  # ----------------------------------------------------------------------------
  # Reject impossible dates, missing dates, empty inputs, and numeric dates.
  testthat::expect_error(beethoven:::spacetime_dates("2023-02-29", "date"))
  testthat::expect_error(beethoven:::spacetime_dates(NA_character_, "date"))
  testthat::expect_error(beethoven:::spacetime_dates(character(), "date"))
  testthat::expect_error(beethoven:::spacetime_dates(20240101, "date"))
})

################################################################################
testthat::test_that("spacetime_expressions", {
  # ----------------------------------------------------------------------------
  # Expose the documented spatial, temporal, and interaction feature groups.
  expressions <- beethoven:::spacetime_expressions()
  testthat::expect_named(
    expressions,
    c("spatial", "temporal", "interaction", "names")
  )
  testthat::expect_length(expressions$spatial, 21L)
  testthat::expect_length(expressions$temporal, 36L)
  testthat::expect_length(expressions$interaction, 4L)

  # ----------------------------------------------------------------------------
  # Feature names must be unique and include the coordinate and trend columns.
  testthat::expect_length(expressions$names, 61L)
  testthat::expect_equal(anyDuplicated(expressions$names), 0L)
  testthat::expect_true(all(
    c(
      "sp_lon",
      "sp_lat",
      "tm_trend_linear",
      "tm_trend_quadratic"
    ) %in%
      expressions$names
  ))
})
