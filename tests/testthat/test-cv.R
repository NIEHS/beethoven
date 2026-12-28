################################################################################
# Test site-based fold assertions without fitting models or starting Spark.
# --- Build complete folds with unequal assessment sizes -----------------------
fn_cv_fixture <- function(chr_sites = letters[1:7], int_folds = 3L) {
  list_assessment <- split(
    chr_sites,
    rep_len(seq_len(int_folds), length(chr_sites))
  )
  stats::setNames(
    lapply(list_assessment, function(x) {
      list(analysis = setdiff(chr_sites, x), assessment = x)
    }),
    paste0("Fold", seq_len(int_folds))
  )
}
# --- Preserve valid memberships, ordering, and attributes ---------------------
testthat::test_that("valid folds are returned unchanged and invisibly", {
  list_folds <- fn_cv_fixture()
  attr(list_folds, "description") <- "unequal fold sizes"
  list_result <- withVisible(beethoven::assert_cv_folds(
    list_folds,
    sites = rev(letters[1:7]),
    v = 3L
  ))
  testthat::expect_identical(list_result$value, list_folds)
  testthat::expect_false(list_result$visible)
})
# --- Validate each inner partition against its outer analysis sites -----------
testthat::test_that("the same assertion validates outer and inner folds", {
  list_outer <- fn_cv_fixture(letters[1:10], 5L)
  testthat::expect_invisible(beethoven::assert_cv_folds(
    list_outer, letters[1:10], 5L
  ))
  for (list_outer_fold in list_outer) {
    list_inner <- fn_cv_fixture(list_outer_fold$analysis, 4L)
    testthat::expect_invisible(beethoven::assert_cv_folds(
      list_inner, list_outer_fold$analysis, 4L
    ))
    # Reject outer assessment sites in either inner membership vector.
    for (chr_partition in c("analysis", "assessment")) {
      list_invalid <- list_inner
      list_invalid[[1L]][[chr_partition]][[1L]] <-
        list_outer_fold$assessment[[1L]]
      testthat::expect_error(beethoven::assert_cv_folds(
        list_invalid, list_outer_fold$analysis, 4L, allow_excluded = TRUE
      ))
    }
  }
})
# --- Permit buffered analysis exclusions while preserving assessment ----------
testthat::test_that("analysis exclusions require explicit permission", {
  list_folds <- fn_cv_fixture()
  list_buffered <- lapply(list_folds, function(x) {
    x$analysis <- setdiff(x$analysis, "a")
    x
  })
  testthat::expect_error(
    beethoven::assert_cv_folds(list_buffered, letters[1:7], 3L),
    "int_analysis_count"
  )
  testthat::expect_invisible(beethoven::assert_cv_folds(
    list_buffered, letters[1:7], 3L, allow_excluded = TRUE
  ))
  testthat::expect_identical(
    beethoven::assert_cv_folds(
      list_buffered, letters[1:7], 3L, allow_excluded = TRUE
    ),
    list_buffered
  )
})
# --- Require exactly one assessment per site in both validation modes ---------
testthat::test_that("missing and repeated assessments are rejected", {
  for (lgl_excluded in c(FALSE, TRUE)) {
    list_missing <- fn_cv_fixture()
    list_missing[[1L]]$assessment <- list_missing[[1L]]$assessment[-1L]
    testthat::expect_error(
      beethoven::assert_cv_folds(
        list_missing, letters[1:7], 3L, allow_excluded = lgl_excluded
      ),
      "int_assessment_count"
    )
    list_repeated <- fn_cv_fixture()
    list_repeated[[2L]] <- list_repeated[[1L]]
    testthat::expect_error(
      beethoven::assert_cv_folds(
        list_repeated, letters[1:7], 3L, allow_excluded = lgl_excluded
      ),
      "int_assessment_count"
    )
  }
})
# --- Reject invalid eligible sites, fold counts, and exclusion flags ----------
testthat::test_that("invalid arguments are rejected", {
  list_folds <- fn_cv_fixture()
  for (x in list(NULL, character(), 1:7, c("a", "a"), c("a", NA_character_))) {
    testthat::expect_error(beethoven::assert_cv_folds(list_folds, x, 3L))
  }
  for (x in list(NULL, NA_integer_, 1L, 2.5, 8L, c(3L, 3L))) {
    testthat::expect_error(beethoven::assert_cv_folds(
      list_folds, letters[1:7], x
    ))
  }
  for (x in list(NULL, NA, "TRUE", 1, c(TRUE, FALSE))) {
    testthat::expect_error(beethoven::assert_cv_folds(
      list_folds, letters[1:7], 3L, allow_excluded = x
    ))
  }
})
# --- Require the declared number of uniquely named fold records ---------------
testthat::test_that("malformed fold lists and field names are rejected", {
  list_folds <- fn_cv_fixture()
  testthat::expect_error(beethoven::assert_cv_folds(
    list_folds[-1L], letters[1:7], 3L
  ))
  testthat::expect_error(beethoven::assert_cv_folds(
    unname(list_folds), letters[1:7], 3L
  ))
  for (chr_names in list(c("A", "A", "B"), c("A", "", "B"))) {
    testthat::expect_error(beethoven::assert_cv_folds(
      stats::setNames(list_folds, chr_names), letters[1:7], 3L
    ))
  }
  list_invalid <- list_folds
  list_invalid[[1L]] <- "not a fold"
  testthat::expect_error(beethoven::assert_cv_folds(
    list_invalid, letters[1:7], 3L
  ))
  list_invalid <- list_folds
  names(list_invalid[[1L]]) <- c("analysis", "analysis")
  testthat::expect_error(beethoven::assert_cv_folds(
    list_invalid, letters[1:7], 3L
  ))
  list_invalid <- list_folds
  names(list_invalid[[1L]]) <- c("analysis", "assessment_sites")
  testthat::expect_error(beethoven::assert_cv_folds(
    list_invalid, letters[1:7], 3L
  ))
})
# --- Reject invalid or overlapping membership vectors ------------------------
testthat::test_that("invalid site memberships are rejected", {
  for (chr_partition in c("analysis", "assessment")) {
    for (x in list(character(), c("a", "a"), NA_character_, "outside", 1:2)) {
      list_invalid <- fn_cv_fixture()
      list_invalid[[1L]][[chr_partition]] <- x
      testthat::expect_error(beethoven::assert_cv_folds(
        list_invalid, letters[1:7], 3L, allow_excluded = TRUE
      ))
    }
  }
  list_overlap <- fn_cv_fixture()
  list_overlap[[1L]]$analysis <- c(
    list_overlap[[1L]]$analysis,
    list_overlap[[1L]]$assessment[[1L]]
  )
  testthat::expect_error(beethoven::assert_cv_folds(
    list_overlap, letters[1:7], 3L, allow_excluded = TRUE
  ))
})
