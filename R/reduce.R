################################################################################
# Functions for merging and joining lists of data.frames.

################################################################################
#' Reduce and merge a list of data tables
#' @description
#' This function takes a list of data tables and merges them together
#'  using the specified columns. It uses the `merge.data.table` function
#'  from the `data.table` package to perform the merge.
#' @param list_in A list of data tables to be merged.
#' @param by The columns to merge the data tables on.
#'   If `NULL`, the function will automatically detect the common column names.
#' @param all.x logical(1). Keeping all rows from the first input.
#' @param all.y logical(1). Keeping all rows from the second input.
#' @return A merged data table.
#' @keywords Post-calculation
#' @examples
#' \dontrun{
#' # Create example data tables
#' dt1 <- data.table(a = 1:3, b = 4:6)
#' dt2 <- data.table(a = 2:4, c = 7:9)
#' dt3 <- data.table(a = 3:5, d = 10:12)
#'
#' # Merge the data tables
#' reduce_merge(list(dt1, dt2, dt3), by = "a")
#' }
#' @importFrom data.table as.data.table merge.data.table
#' @export
reduce_merge <- function(
  list_in,
  by = c("site_id", "time"),
  all.x = TRUE,
  all.y = FALSE
) {
  # ----------------------------------------------------------------------------
  list_check <- sapply(list_in, nrow)
  list_checkdiff <- diff(list_check)
  # ----------------------------------------------------------------------------
  all.y <- if (any(list_checkdiff > 0)) TRUE else all.y
  # ----------------------------------------------------------------------------
  for (i in seq_along(list_in)) {
    list_in[[i]] <- data.table::as.data.table(list_in[[i]])
  }
  # ----------------------------------------------------------------------------
  Reduce(
    function(x, y) {
      by <- if (is.null(by)) intersect(names(x), names(y)) else by
      data.table::merge.data.table(x, y, by = by, all.x = all.x, all.y = all.y)
    },
    list_in
  )
}

################################################################################
#' Combine dynamically branched sublists based on common column names
#' @description
#' This function combines the sublists of dynamically branched targets object
#' as a preprocessor for `reduce_merge` function.
#' @keywords prediction
#' @param df_list list(1). List of data frames with common column names.
#' Typically the output of a dynamically branched target.
#' @return a list object, with data frames combined by common column names.
#' @keywords Utility
#' @export
reduce_list <- function(list) {
  # ----------------------------------------------------------------------------
  # Create a named list to group data frames by their column names
  grouped_dfs <- list()
  # ----------------------------------------------------------------------------
  # Iterate over each data frame in the list
  for (df in list) {
    # Get the column names of the current data frame
    col_names <- paste(sort(colnames(df)), collapse = ",")
    # --------------------------------------------------------------------------
    # Check if this set of column names already exists in the grouped list
    if (!col_names %in% names(grouped_dfs)) {
      grouped_dfs[[col_names]] <- list()
    }
    # --------------------------------------------------------------------------
    # Append the current data frame to the list for its column names
    grouped_dfs[[col_names]] <- append(grouped_dfs[[col_names]], list(df))
  }
  # ----------------------------------------------------------------------------
  # Combine data frames with the same column names
  combined_list <- lapply(
    grouped_dfs,
    function(dfs) {
      do.call(rbind, dfs)
    }
  )
  # ----------------------------------------------------------------------------
  # Assign numeric names to the combined list
  names(combined_list) <- seq_along(combined_list)
  combined_list
}

################################################################################
