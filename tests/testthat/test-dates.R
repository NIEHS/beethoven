################################################################################
# Unit and integration tests for date-related functions.
# Files: R/dates.R

################################################################################
testthat::test_that("split_dates", {
  testthat::expect_no_error(
    sd1 <- beethoven::split_dates(c("2022-01-01", "2022-12-31"), 5, year = TRUE)
  )
  testthat::expect_true(is.list(sd1))
  # all lists are 5 because dates are within same year
  testthat::expect_true(unlist(unique(lapply(sd1, length))) == 5)

  testthat::expect_no_error(
    sd2 <- beethoven::split_dates(c("2022-12-01", "2023-01-31"), 20)
  )
  testthat::expect_true(is.list(sd2))
  testthat::expect_length(sd2, 4)
  testthat::expect_length(unlist(unique(lapply(sd2, length))), 2)

  testthat::expect_no_error(
    sd3 <- beethoven::split_dates(
      c("2022-12-01", "2023-01-29"),
      5,
      year = FALSE
    )
  )
  # all lists are 5 because year = FALSE
  testthat::expect_true(unlist(unique(lapply(sd3, length))) == 5)

  # julian dates
  testthat::expect_no_error(
    sd4 <- beethoven::split_dates(
      c("2022-01-01", "2022-01-05"),
      5,
      julian = TRUE
    )
  )
  testthat::expect_equal(nchar(sd4[[1]][[1]]), 7)
})


################################################################################
testthat::test_that("fl_dates", {
  testthat::expect_no_error(
    sd2 <- beethoven::split_dates(c("2022-01-01", "2022-12-31"), 10)
  )
  testthat::expect_no_error(fl2 <- beethoven::fl_dates(sd2[[1]]))
  testthat::expect_length(fl2, 2)
  testthat::expect_equal(fl2, c("2022-01-01", "2022-01-10"))
})
