################################################################################
# --- Validate site membership in a cross-validation partition -----------------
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
  # --- Validate the eligible sites and fold structure -------------------------
  checkmate::assert_character(
    sites,
    any.missing = FALSE,
    unique = TRUE,
    min.len = 1L
  )
  checkmate::assert_int(v, lower = 2L, upper = length(sites))
  checkmate::assert_flag(allow_excluded)
  checkmate::assert_list(folds, types = "list", len = v, names = "unique")
  # --- Check nonempty, disjoint memberships within the eligible site set ------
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
  # --- Count each site's assessment and analysis appearances ------------------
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
