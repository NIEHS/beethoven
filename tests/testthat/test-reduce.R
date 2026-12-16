################################################################################
# Unit and integration tests for list reduction functions.
# Primary files: R/reduce.R

################################################################################
testthat::test_that("reduce_merge", {
  # ----------------------------------------------------------------------------
  # Align multiple tables and retain missing values.
  tables <- list(
    data.frame(site_id = c("B", "A"), value_a = c(NA_real_, 1)),
    data.frame(site_id = c("C", "B"), value_b = c(30, 20)),
    data.frame(site_id = c("A", "C"), value_c = c(100, 300))
  )

  result <- beethoven::reduce_merge(
    tables,
    by = "site_id",
    all.x = TRUE,
    all.y = TRUE
  )

  testthat::expect_s3_class(result, "data.table")
  testthat::expect_equal(
    as.data.frame(result),
    data.frame(
      site_id = c("A", "B", "C"),
      value_a = c(1, NA_real_, NA_real_),
      value_b = c(NA_real_, 20, 30),
      value_c = c(100, NA_real_, 300)
    )
  )

  # ----------------------------------------------------------------------------
  # Use both site_id and time as the default keys.
  hours <- as.POSIXct(
    c("2018-01-01 00:00:00", "2018-01-01 01:00:00"),
    tz = "UTC"
  )
  left <- data.frame(
    site_id = c("A", "A", "B"),
    time = hours[c(1, 2, 1)],
    value_a = c(1, 2, 3)
  )
  right <- data.frame(
    site_id = c("B", "A", "A"),
    time = hours[c(1, 2, 1)],
    value_b = c(30, 20, 10)
  )

  result <- beethoven::reduce_merge(list(left, right))
  expected <- left
  expected$value_b <- c(10, 20, 30)

  testthat::expect_equal(as.data.frame(result), expected)

  # ----------------------------------------------------------------------------
  # Infer common columns when by is NULL.
  tables <- list(
    data.frame(id = c(2L, 1L), value_a = c(20, 10)),
    data.frame(id = c(1L, 2L), value_b = c(100, 200)),
    data.frame(id = c(2L, 1L), value_c = c(2000, 1000))
  )

  result <- beethoven::reduce_merge(tables, by = NULL)

  testthat::expect_equal(
    as.data.frame(result),
    data.frame(
      id = c(1L, 2L),
      value_a = c(10, 20),
      value_b = c(100, 200),
      value_c = c(1000, 2000)
    )
  )

  # ----------------------------------------------------------------------------
  # Respect join options for equal-sized inputs.
  tables <- list(
    data.frame(site_id = c("A", "B"), value_a = c(1, 2)),
    data.frame(site_id = c("B", "C"), value_b = c(20, 30))
  )

  left <- beethoven::reduce_merge(tables, by = "site_id")
  inner <- beethoven::reduce_merge(
    tables,
    by = "site_id",
    all.x = FALSE,
    all.y = FALSE
  )
  right <- beethoven::reduce_merge(
    tables,
    by = "site_id",
    all.x = FALSE,
    all.y = TRUE
  )

  testthat::expect_equal(
    as.data.frame(left),
    data.frame(
      site_id = c("A", "B"),
      value_a = c(1, 2),
      value_b = c(NA_real_, 20)
    )
  )
  testthat::expect_equal(
    as.data.frame(inner),
    data.frame(site_id = "B", value_a = 2, value_b = 20)
  )
  testthat::expect_equal(
    as.data.frame(right),
    data.frame(
      site_id = c("B", "C"),
      value_a = c(2, NA_real_),
      value_b = c(20, 30)
    )
  )

  # ----------------------------------------------------------------------------
  # Retain right-only rows when a later input is larger.
  tables <- list(
    data.frame(site_id = c("A", "B"), value_a = c(1, 2)),
    data.frame(site_id = c("B", "C", "D"), value_b = c(20, 30, 40))
  )

  # The helper currently overrides all.y = FALSE when row counts increase.
  result <- beethoven::reduce_merge(
    tables,
    by = "site_id",
    all.x = TRUE,
    all.y = FALSE
  )

  testthat::expect_equal(
    as.data.frame(result),
    data.frame(
      site_id = c("A", "B", "C", "D"),
      value_a = c(1, 2, NA_real_, NA_real_),
      value_b = c(NA_real_, 20, 30, 40)
    )
  )

  # ----------------------------------------------------------------------------
  # Return a single input as a data.table.
  input <- data.frame(site_id = c("B", "A"), value = c(2, NA_real_))

  result <- beethoven::reduce_merge(list(input), by = "site_id")

  testthat::expect_s3_class(result, "data.table")
  testthat::expect_equal(as.data.frame(result), input)
})

################################################################################
testthat::test_that("reduce_list", {
  l1 <- list(
    data.frame(a = 1:3, b = 4:6),
    data.frame(a = 7:9, b = 10:12)
  )
  testthat::expect_no_error(rl1 <- beethoven::reduce_list(l1))
  testthat::expect_true(is.list(rl1))
  testthat::expect_length(rl1, 1)
  testthat::expect_s3_class(rl1[[1]], "data.frame")
  testthat::expect_equal(dim(rl1[[1]]), c(6, 2))

  l2 <- append(l1, list(data.frame(c = 13:15, d = 16:18)))
  testthat::expect_no_error(rl2 <- beethoven::reduce_list(l2))
  testthat::expect_true(is.list(rl2))
  testthat::expect_length(rl2, 2)
  testthat::expect_s3_class(rl2[[2]], "data.frame")
  testthat::expect_equal(dim(rl2[[2]]), c(3, 2))
})
