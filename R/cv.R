################################################################################
# Validate site membership in a cross-validation partition.
#' Assert complete site coverage across cross-validation folds
#'
#' Validate one outer partition or one set of inner folds using its eligible
#' site IDs. Every eligible site must occur in assessment exactly once.
#'
#' @param folds Uniquely named list of folds. Each fold contains character
#'   vectors named `analysis` and `assessment`, with unique, nonmissing IDs.
#' @param sites Character vector of unique, nonmissing eligible site IDs.
#'   For inner folds, supply the corresponding outer analysis sites.
#' @param v Integer number of folds, at least two.
#' @param allow_excluded Logical. Allow sites to be omitted from analysis
#'   because of buffering. Defaults to FALSE, requiring each site in analysis
#'   exactly `v - 1` times. Assessment coverage is always complete.
#'
#' @details
#' Analysis and assessment must both be nonempty, contain only eligible
#' sites, and be disjoint within each fold. With `allow_excluded = TRUE`,
#' analysis membership may range from zero to `v - 1` folds per site.
#' This option permits exclusions but does not verify their spatial distance.
#' The function validates one partition; call it separately for each outer
#' training set when checking nested inner folds.
#'
#' @return The original `folds` list, invisibly. Invalid partitions raise
#'   a checkmate assertion error.
#' @export
#' @examples
#' list_folds <- list(
#'   Fold1 = list(analysis = c("c", "d"), assessment = c("a", "b")),
#'   Fold2 = list(analysis = c("a", "b"), assessment = c("c", "d"))
#' )
#' assert_cv_folds(list_folds, sites = letters[1:4], v = 2L)
assert_cv_folds <- function(folds, sites, v, allow_excluded = FALSE) {
  # ----------------------------------------------------------------------------
  # Validate the eligible sites and fold structure.
  checkmate::assert_character(
    sites,
    any.missing = FALSE,
    unique = TRUE,
    min.len = 1L
  )
  checkmate::assert_int(v, lower = 2L, upper = length(sites))
  checkmate::assert_flag(allow_excluded)
  checkmate::assert_list(folds, types = "list", len = v, names = "unique")
  # ----------------------------------------------------------------------------
  # Check nonempty, disjoint memberships within the eligible site set.
  for (list_fold in folds) {
    checkmate::assert_names(
      names(list_fold),
      type = "unique",
      must.include = c("analysis", "assessment")
    )
    checkmate::assert_character(
      list_fold$analysis,
      any.missing = FALSE,
      unique = TRUE,
      min.len = 1L
    )
    checkmate::assert_character(
      list_fold$assessment,
      any.missing = FALSE,
      unique = TRUE,
      min.len = 1L
    )
    checkmate::assert_subset(list_fold$analysis, sites)
    checkmate::assert_subset(list_fold$assessment, sites)
    checkmate::assert_disjunct(list_fold$analysis, list_fold$assessment)
  }
  # ----------------------------------------------------------------------------
  # Count each site's assessment and analysis appearances.
  chr_assessment <- unlist(lapply(folds, "[[", "assessment"), use.names = FALSE)
  chr_analysis <- unlist(lapply(folds, "[[", "analysis"), use.names = FALSE)
  int_assessment_count <- tabulate(
    match(chr_assessment, sites),
    nbins = length(sites)
  )
  int_analysis_count <- tabulate(
    match(chr_analysis, sites),
    nbins = length(sites)
  )
  checkmate::assert_integer(int_assessment_count, lower = 1L, upper = 1L)
  checkmate::assert_integer(
    int_analysis_count,
    lower = if (allow_excluded) 0L else v - 1L,
    upper = v - 1L
  )
  invisible(folds)
}
################################################################################
# Score candidate predictions and select the lowest pooled MAE
#' Select the best candidate parameters using pooled MAE
#'
#' Score out-of-fold predictions in Parquet without collecting the full table.
#' Each observation receives equal weight, even when fold sizes differ.
#'
#' @param input Character vector of prediction Parquet files or directories.
#' @param params Data frame with one row per candidate, in prediction order.
#' @param yvar Name of the observed response column.
#' @param n_obs Expected number of observations across the assessment folds.
#'
#' @details
#' Predictions must be named `candidate_001`, `candidate_002`, and so on,
#' matching [fit_xgb_spark()] with `stage = "candidate"`. Every candidate
#' must have `n_obs` complete response-prediction pairs and finite MAE.
#' Counts check completeness, but do not check uniqueness of site-time keys.
#' Ties select the first candidate in parameter-grid order.
#'
#' @return A list containing `eval`, a data frame of candidate IDs, counts,
#'   MAE, parameters, and selection flags; and `params`, the selected row
#'   of the supplied parameter grid.
#' @seealso [count_sites()]
#' @export
select_best <- function(
  input,
  params,
  yvar,
  n_obs
) {
  # ----------------------------------------------------------------------------
  # Validate the grid, response name, and expected observation count.
  checkmate::assert_data_frame(params, min.rows = 1L)
  checkmate::assert_string(yvar, min.chars = 1L)
  checkmate::assert_count(n_obs, positive = TRUE)

  # ----------------------------------------------------------------------------
  # Aggregate all candidate errors in one query.
  db_connection <- parquet_connect(input)
  on.exit(parquet_close(db_connection), add = TRUE)
  int_candidate <- seq_len(nrow(params))
  chr_response_sql <- as.character(DBI::dbQuoteIdentifier(db_connection, yvar))
  chr_prediction_sql <- as.character(DBI::dbQuoteIdentifier(
    db_connection,
    sprintf("candidate_%03d", int_candidate)
  ))
  chr_error_sql <- paste(chr_prediction_sql, "-", chr_response_sql)
  chr_loss_sql <- sprintf(
    "COUNT(%s) AS n_%d, AVG(ABS(%s)) AS mae_%d",
    chr_error_sql,
    int_candidate,
    chr_error_sql,
    int_candidate
  )
  df_summary <- DBI::dbGetQuery(
    db_connection,
    paste0(
      "SELECT COUNT(*) AS n_total, ",
      paste(chr_loss_sql, collapse = ", "),
      " FROM parquet_data"
    )
  )

  # ----------------------------------------------------------------------------
  # Retain scores and verify complete, finite candidate evaluations.
  df_eval <- data.frame(
    candidate = int_candidate,
    n_obs = as.numeric(unlist(
      df_summary[paste0("n_", int_candidate)],
      use.names = FALSE
    )),
    mae = as.numeric(unlist(
      df_summary[paste0("mae_", int_candidate)],
      use.names = FALSE
    )),
    params
  )
  checkmate::assert_true(df_summary$n_total == n_obs)
  checkmate::assert_true(all(df_eval$n_obs == n_obs))
  checkmate::assert_numeric(
    df_eval$mae,
    lower = 0,
    finite = TRUE,
    any.missing = FALSE
  )

  # ----------------------------------------------------------------------------
  # Select the first minimum and preserve the supplied parameter row.
  int_best <- which.min(df_eval$mae)
  df_eval$selected <- df_eval$candidate == int_best
  list(eval = df_eval, params = params[int_best, , drop = FALSE])
}
