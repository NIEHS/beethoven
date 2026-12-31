################################################################################
#' Impute predictors using a fitted low-rank matrix model
#'
#' Fit and complete a training matrix with softImpute, or fill missing
#' predictors in new rows using a previously fitted model.
#'
#' @param x Unscaled numeric matrix containing predictors only. Missing values
#'   may be `NA` or `NaN`; infinite values are not supported. Every row must
#'   contain an observed value. Training additionally requires at least two
#'   rows and columns, with an observed value in every column.
#' @param fit `NULL` to fit a training matrix, or a saved softImpute list,
#'   such as the `fit` element returned by this function, to impute new rows.
#'   New data must have the same predictor columns in the same order.
#' @param ... Arguments passed to [softImpute::softImpute()] when `fit` is
#'   `NULL`, including `rank.max`, `lambda`, `type`, `thresh`, `maxit`,
#'   `trace.it`, `warm.start`, and `final.svd`. Defaults follow softImpute.
#'   These arguments must be omitted when supplying a fitted model.
#'
#' @details
#' Training uses [softImpute::softImpute()] followed by
#' [softImpute::complete()], matching the training imputation workflow.
#' Predictor names are saved in the fit's `columns` attribute when available.
#' Existing softImpute fits without that attribute are also accepted; the
#' caller must ensure their predictor order matches the new matrix.
#'
#' With `fit` supplied, the training column factors and singular values stay
#' fixed. Row scores are estimated from each new row's observed predictors
#' using the basis `v %*% diag(sqrt(d))` and the fit's saved `lambda` as a
#' ridge penalty. For `lambda = 0`, this is a least-squares projection.
#' Rows with the same missing columns share a matrix decomposition, and
#' results do not depend on which other new rows are processed together.
#' A zero-rank fit imputes zero. Fits or matrices with `biScale` attributes
#' are rejected because their transformations require separate handling.
#'
#' Supplying `fit` always uses the new-row calculation; to reproduce the
#' original training completion, use [softImpute::complete()] with that fit.
#' Observed entries, dimensions, dimnames, and row order are preserved.
#' The function neither selects predictors nor uses an outcome column.
#'
#' @return A list containing `imputed`, the completed numeric matrix, and
#'   `fit`, the softImpute model. A supplied fit is returned unchanged.
#' @examples
#' mat_train <- cbind(a = 1:6, b = 2 * (1:6), c = 3 * (1:6))
#' mat_train[2L, 2L] <- NA_real_
#' list_train <- impute(mat_train, rank.max = 1L, type = "svd")
#' mat_test <- matrix(c(7, NA, 21), nrow = 1L,
#'   dimnames = list("new_site", colnames(mat_train)))
#' list_test <- impute(mat_test, fit = list_train$fit)
#' list_test$imputed
#' @export
impute <- function(
  x,
  fit = NULL,
  ...
) {
  # ----------------------------------------------------------------------------
  # Validate the predictor matrix.
  checkmate::assert_matrix(x, mode = "numeric", min.cols = 1L)
  checkmate::assert_false(any(is.infinite(x)))
  checkmate::assert_false(any(grepl("^biScale", names(attributes(x)))))
  checkmate::assert_true(all(rowSums(!is.na(x)) > 0L))
  if (!is.null(colnames(x))) {
    checkmate::assert_names(colnames(x), type = "unique")
  }
  # ----------------------------------------------------------------------------
  # Fit and complete the training matrix.
  if (is.null(fit)) {
    checkmate::assert_matrix(x, min.rows = 2L, min.cols = 2L)
    checkmate::assert_true(all(colSums(!is.na(x)) > 0L))
    list_fit <- softImpute::softImpute(x, ...)
    attr(list_fit, "columns") <- colnames(x)
    mat_imputed <- softImpute::complete(x, list_fit)
    checkmate::assert_true(all(is.finite(mat_imputed)))
    return(list(imputed = mat_imputed, fit = list_fit))
  }
  # ----------------------------------------------------------------------------
  # Validate the saved fit and predictor order.
  checkmate::assert_list(list(...), len = 0L)
  checkmate::assert_list(fit)
  checkmate::assert_names(names(fit), must.include = c("u", "d", "v"))
  checkmate::assert_false(any(grepl("^biScale", names(attributes(fit)))))
  checkmate::assert_numeric(
    fit$d,
    lower = 0,
    any.missing = FALSE,
    finite = TRUE
  )
  mat_vectors <- as.matrix(fit$v)
  checkmate::assert_matrix(
    mat_vectors,
    mode = "numeric",
    nrows = ncol(x),
    ncols = length(fit$d),
    any.missing = FALSE
  )
  checkmate::assert_true(all(is.finite(mat_vectors)))
  chr_columns <- attr(fit, "columns", exact = TRUE)
  if (!is.null(chr_columns)) {
    checkmate::assert_names(colnames(x), identical.to = chr_columns)
  }
  num_lambda <- attr(fit, "lambda", exact = TRUE)
  checkmate::assert_number(num_lambda, lower = 0, finite = TRUE)
  # ----------------------------------------------------------------------------
  # Retain complete rows and handle a zero-rank model.
  mat_imputed <- x
  int_missing_rows <- which(rowSums(is.na(x)) > 0L)
  if (!length(int_missing_rows)) {
    return(list(imputed = mat_imputed, fit = fit))
  }
  lgl_components <- fit$d > 0
  if (!any(lgl_components)) {
    mat_imputed[is.na(mat_imputed)] <- 0
    return(list(imputed = mat_imputed, fit = fit))
  }
  # ----------------------------------------------------------------------------
  # Group new rows by their missing predictor columns.
  mat_basis <- sweep(
    mat_vectors[, lgl_components, drop = FALSE],
    2L,
    sqrt(fit$d[lgl_components]),
    "*"
  )
  list_missing_rows <- split(
    int_missing_rows,
    apply(
      is.na(x[int_missing_rows, , drop = FALSE]),
      1L,
      function(x) paste(which(x), collapse = ",")
    )
  )
  # ----------------------------------------------------------------------------
  # Estimate new row scores with the training column factors fixed.
  for (int_rows in list_missing_rows) {
    int_missing <- which(is.na(x[int_rows[[1L]], ]))
    int_observed <- setdiff(seq_len(ncol(x)), int_missing)
    list_basis_svd <- svd(mat_basis[int_observed, , drop = FALSE])
    num_cutoff <- if (num_lambda == 0) {
      sqrt(.Machine$double.eps) * max(list_basis_svd$d)
    } else {
      0
    }
    lgl_basis_rank <- list_basis_svd$d > num_cutoff
    num_weights <- rep(0, length(list_basis_svd$d))
    num_weights[lgl_basis_rank] <- list_basis_svd$d[lgl_basis_rank] /
      (list_basis_svd$d[lgl_basis_rank]^2 + num_lambda)
    mat_projection <- tcrossprod(
      sweep(list_basis_svd$u, 2L, num_weights, "*"),
      list_basis_svd$v
    )
    mat_scores <- x[int_rows, int_observed, drop = FALSE] %*% mat_projection
    mat_imputed[int_rows, int_missing] <- tcrossprod(
      mat_scores,
      mat_basis[int_missing, , drop = FALSE]
    )
  }
  # ----------------------------------------------------------------------------
  # Return completed predictors and the unchanged training fit.
  checkmate::assert_true(all(is.finite(mat_imputed)))
  list(imputed = mat_imputed, fit = fit)
}
