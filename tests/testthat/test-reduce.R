################################################################################
# Unit and integration tests for list reduction functions.
# Files: R/reduce.R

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
