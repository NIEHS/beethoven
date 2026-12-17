################################################################################
# --- Create training and withheld matrices with a known low-rank structure ----
fn_impute_fixture <- function() {
  withr::local_seed(42)
  mat_basis <- matrix(c(1, 2, 1, -1, 3, 1, -2, 2), nrow = 2L)
  mat_train <- matrix(stats::rnorm(60), ncol = 2L) %*% mat_basis
  mat_test <- matrix(stats::rnorm(16), ncol = 2L) %*% mat_basis
  colnames(mat_train) <- colnames(mat_test) <- paste0("feature_", 1:4)
  rownames(mat_test) <- paste0("site_", 1:8)
  list(train = mat_train, test = mat_test)
}
# --- Match direct softImpute fitting and completion ---------------------------
testthat::test_that("training forwards softImpute options and preserves data", {
  list_data <- fn_impute_fixture()
  mat_train <- list_data$train
  mat_train[cbind(c(1L, 3L, 5L), c(2L, 3L, 4L))] <- NA_real_
  list_args <- list(
    rank.max = 2L,
    lambda = 0.5,
    type = "svd",
    thresh = 1e-7,
    maxit = 200L,
    trace.it = FALSE,
    final.svd = TRUE
  )
  list_expected <- do.call(
    softImpute::softImpute, c(list(x = mat_train), list_args)
  )
  list_actual <- do.call(beethoven::impute, c(list(x = mat_train), list_args))
  testthat::expect_equal(
    list_actual$imputed,
    softImpute::complete(mat_train, list_expected)
  )
  testthat::expect_equal(list_actual$fit$d, list_expected$d)
  testthat::expect_equal(list_actual$fit$v, list_expected$v)
  testthat::expect_identical(attr(list_actual$fit, "lambda"), 0.5)
  testthat::expect_identical(
    attr(list_actual$fit, "columns"), colnames(mat_train)
  )
  testthat::expect_identical(
    list_actual$imputed[!is.na(mat_train)], mat_train[!is.na(mat_train)]
  )
  testthat::expect_true(all(is.finite(list_actual$imputed)))
})
# --- Accept alternate solvers and warm starts ---------------------------------
testthat::test_that("training supports ALS options and an SVD warm start", {
  list_data <- fn_impute_fixture()
  list_als <- withr::with_seed(10, beethoven::impute(
    list_data$train,
    rank.max = 2L,
    lambda = 0.5,
    type = "als",
    final.svd = FALSE,
    maxit = 200L
  ))
  testthat::expect_equal(list_als$imputed, list_data$train)
  testthat::expect_identical(attr(list_als$fit, "lambda"), 0.5)
  list_svd <- beethoven::impute(
    list_data$train,
    rank.max = 2L,
    lambda = 0.5,
    type = "svd",
    warm.start = list_als$fit
  )
  testthat::expect_equal(list_svd$imputed, list_data$train)
  testthat::expect_length(list_svd$fit$d, 2L)
})
# --- Reconstruct held-out rows without changing the saved fit -----------------
testthat::test_that("new rows use fixed factors and retain observed values", {
  list_data <- fn_impute_fixture()
  list_train <- beethoven::impute(list_data$train, type = "svd")
  mat_test <- list_data$test
  mat_test[cbind(c(1L, 2L, 3L, 4L, 4L), c(3L, 3L, 4L, 3L, 4L))] <- NA_real_
  chr_fit <- withr::local_tempfile(fileext = ".qs")
  qs2::qs_save(list_train$fit, chr_fit)
  list_fit <- qs2::qs_read(chr_fit)
  list_test <- beethoven::impute(mat_test, fit = list_fit)
  testthat::expect_equal(list_test$imputed, list_data$test, tolerance = 1e-8)
  testthat::expect_identical(list_test$fit, list_fit)
  testthat::expect_identical(dimnames(list_test$imputed), dimnames(mat_test))
  testthat::expect_identical(
    list_test$imputed[!is.na(mat_test)], mat_test[!is.na(mat_test)]
  )
  # --- Preserve results across batch boundaries and row orders ----------------
  mat_batched <- do.call(rbind, lapply(seq_len(nrow(mat_test)), function(x) {
    beethoven::impute(mat_test[x, , drop = FALSE], fit = list_fit)$imputed
  }))
  testthat::expect_equal(mat_batched, list_test$imputed)
  int_reverse <- rev(seq_len(nrow(mat_test)))
  list_reverse <- beethoven::impute(mat_test[int_reverse, ], fit = list_fit)
  testthat::expect_equal(list_reverse$imputed, list_test$imputed[int_reverse, ])
})
# --- Compare regularized predictions with an independent ridge solution -------
testthat::test_that("new row scores use the saved regularization strength", {
  list_data <- fn_impute_fixture()
  list_train <- beethoven::impute(list_data$train, lambda = 0.5, type = "svd")
  mat_test <- list_data$test
  mat_test[1L, 2:4] <- NA_real_
  mat_test[2L, 3:4] <- NA_real_
  mat_expected <- mat_test
  mat_basis <- list_train$fit$v %*% diag(sqrt(list_train$fit$d))
  for (int_row in 1:2) {
    int_observed <- which(!is.na(mat_test[int_row, ]))
    int_missing <- which(is.na(mat_test[int_row, ]))
    mat_observed <- mat_basis[int_observed, , drop = FALSE]
    mat_scores <- solve(
      crossprod(mat_observed) + diag(0.5, ncol(mat_basis)),
      crossprod(mat_observed, mat_test[int_row, int_observed])
    )
    mat_expected[int_row, int_missing] <-
      mat_basis[int_missing, , drop = FALSE] %*% mat_scores
  }
  list_test <- beethoven::impute(mat_test, fit = list_train$fit)
  testthat::expect_equal(list_test$imputed, mat_expected, tolerance = 1e-10)
})
# --- Handle incomplete information with an unregularized minimum-norm solve ---
testthat::test_that("rank-deficient observations produce finite row scores", {
  list_data <- fn_impute_fixture()
  list_train <- beethoven::impute(list_data$train, type = "svd")
  mat_test <- list_data$test[1L, , drop = FALSE]
  mat_test[, 2:4] <- NA_real_
  mat_basis <- list_train$fit$v %*% diag(sqrt(list_train$fit$d))
  num_scores <- mat_test[1L, 1L] * mat_basis[1L, ] / sum(mat_basis[1L, ]^2)
  list_test <- beethoven::impute(mat_test, fit = list_train$fit)
  testthat::expect_equal(
    unname(list_test$imputed[1L, 2:4]),
    drop(mat_basis[2:4, , drop = FALSE] %*% num_scores)
  )
})
# --- Reuse previously saved raw softImpute fits -------------------------------
testthat::test_that("legacy fits work without stored predictor names", {
  list_data <- fn_impute_fixture()
  list_fit <- softImpute::softImpute(list_data$train, type = "svd")
  mat_test <- list_data$test
  mat_test[, 4L] <- NA_real_
  list_test <- beethoven::impute(mat_test, fit = list_fit)
  testthat::expect_equal(list_test$imputed, list_data$test, tolerance = 1e-8)
  testthat::expect_identical(list_test$fit, list_fit)
})
# --- Accept the vector factors returned for one-component fits ----------------
testthat::test_that("single-component fits apply to new rows", {
  mat_train <- cbind(a = 1:6, b = 2 * (1:6), c = 3 * (1:6))
  list_train <- beethoven::impute(mat_train, rank.max = 1L, type = "svd")
  mat_test <- matrix(
    c(7, NA, 21),
    nrow = 1L,
    dimnames = list("new_site", colnames(mat_train))
  )
  mat_expected <- mat_test
  mat_expected[1L, 2L] <- 14
  list_test <- beethoven::impute(mat_test, fit = list_train$fit)
  testthat::expect_equal(list_test$imputed, mat_expected)
  testthat::expect_identical(list_test$fit, list_train$fit)
})
# --- Preserve complete or empty batches and support a zero-rank fit -----------
testthat::test_that("complete batches and zero-rank fits are supported", {
  list_data <- fn_impute_fixture()
  list_train <- beethoven::impute(list_data$train, type = "svd")
  testthat::expect_identical(
    beethoven::impute(list_data$test, fit = list_train$fit)$imputed,
    list_data$test
  )
  mat_empty <- list_data$test[integer(), , drop = FALSE]
  testthat::expect_identical(
    beethoven::impute(mat_empty, fit = list_train$fit)$imputed,
    mat_empty
  )
  list_zero <- beethoven::impute(list_data$train, lambda = 1e6, type = "svd")
  mat_test <- list_data$test
  mat_test[1L, 1L] <- NaN
  mat_expected <- mat_test
  mat_expected[1L, 1L] <- 0
  testthat::expect_equal(
    beethoven::impute(mat_test, fit = list_zero$fit)$imputed,
    mat_expected
  )
})
# --- Reject incompatible predictors, fits, and unsupported transformations ----
testthat::test_that("invalid imputation requests fail before modifying data", {
  list_data <- fn_impute_fixture()
  list_train <- beethoven::impute(list_data$train, type = "svd")
  testthat::expect_error(beethoven::impute(
    list_data$test[, 4:1], fit = list_train$fit
  ))
  testthat::expect_error(beethoven::impute(
    list_data$test[, 1:3], fit = list_train$fit
  ))
  testthat::expect_error(beethoven::impute(
    list_data$test, fit = list_train$fit, lambda = 1
  ))
  mat_missing <- list_data$test
  mat_missing[1L, ] <- NA_real_
  testthat::expect_error(beethoven::impute(mat_missing, fit = list_train$fit))
  mat_missing <- list_data$train
  mat_missing[, 1L] <- NA_real_
  testthat::expect_error(beethoven::impute(mat_missing))
  mat_infinite <- list_data$test
  mat_infinite[1L, 1L] <- Inf
  testthat::expect_error(beethoven::impute(mat_infinite, fit = list_train$fit))
  testthat::expect_error(beethoven::impute(as.data.frame(list_data$train)))
  list_scaled <- list_train$fit
  attr(list_scaled, "biScale:column") <- list(center = 0, scale = 1)
  testthat::expect_error(beethoven::impute(list_data$test, fit = list_scaled))
  mat_scaled <- list_data$train
  attr(mat_scaled, "biScale:column") <- list(center = 0, scale = 1)
  testthat::expect_error(beethoven::impute(mat_scaled))
  list_invalid <- list_train$fit
  attr(list_invalid, "lambda") <- NULL
  testthat::expect_error(beethoven::impute(list_data$test, fit = list_invalid))
  list_invalid <- list_train$fit
  list_invalid$v[1L, 1L] <- Inf
  testthat::expect_error(beethoven::impute(list_data$test, fit = list_invalid))
})
