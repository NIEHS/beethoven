################################################################################
#' Assemble a validated covariate path manifest
#'
#' Combine compatible completed calculations for one requested source and scope.
#' Completion metadata selects candidate files; their actual keys and columns
#' are then checked again. The function returns paths and can publish the QS
#' character-vector manifest consumed by source merge steps.
#'
#' @param request The complete source request accepted by plan(). For a named
#'   hourly-batch manifest, call this function for each batch in the source
#'   script and save the resulting named list there.
#' @param input Completion-record paths or directories, records returned by
#'   qs_read(), coverage() objects, or nested lists combining these inputs.
#' @param output Optional destination .qs file.
#'   NULL returns paths without writing.
#' @param site_id Site key column shared by the selected Parquet files.
#' @param time_id Temporal key column; NULL uses the coverage() defaults.
#'
#' @return A sorted, unique character vector of absolute Parquet file paths.
#'   Incomplete coverage and duplicate site/period rows are errors, and an
#'   existing output manifest remains untouched if validation fails. Files
#'   containing overlapping variable outputs or stale rows must first be joined
#'   or filtered by the source script. This function does not rewrite Parquet
#'   data or resolve competing values automatically. Reused files may contain
#'   rows outside the requested scope; consumers must join to the requested
#'   site/time index as in the pipeline.
#' @export
manifest <- function(
  request,
  input,
  output = NULL,
  site_id = "site_id",
  time_id = NULL
) {
  # ----------------------------------------------------------------------------
  # Select compatible completed work and require the full requested coverage.
  list_request <- plan_normalize(request)$request
  checkmate::assert_string(
    output, min.chars = 1L, pattern = "\\.qs$", null.ok = TRUE
  )
  list_plan <- plan(request = list_request, coverage = input)
  checkmate::assert_list(
    list_plan$missing, len = 0L,
    .var.name = "complete requested coverage before publishing a manifest"
  )
  chr_paths <- sort(unique(as.character(unlist(lapply(
    list_plan$reuse, function(list_record) list_record$paths
  ), use.names = FALSE))))
  # ----------------------------------------------------------------------------
  # Verify current output keys and columns instead of trusting metadata alone.
  if (length(chr_paths)) {
    df_before <- plan_file_info(chr_paths)
    list_actual <- coverage(
      input = chr_paths, request = list_request,
      site_id = site_id, time_id = time_id
    )
    checkmate::assert_data_frame(
      list_actual$invalid, nrows = 0L,
      .var.name = "selected output files with valid keys and schemas"
    )
    list_checked <- plan(list_request, list_actual)
    checkmate::assert_list(
      list_checked$missing, len = 0L,
      .var.name = "actual output rows covering the full request"
    )
    checkmate::assert_data_frame(list_checked$invalid, nrows = 0L)
    chr_paths <- sort(unique(unlist(lapply(
      list_checked$reuse, function(list_record) list_record$paths
    ), use.names = FALSE)))
    # --------------------------------------------------------------------------
    # A path-only manifest must also be safe when its files are read as rows.
    # Variable-wise coverage alone could hide duplicate rows across columns.
    list_rows <- list_request
    list_rows["variables"] <- list(NULL)
    list_rows$settings$filters <- NULL
    if (is.null(list_request$settings$filters)) {
      list_row_coverage <- list_actual
      list_row_coverage$request <- list_rows
      list_row_coverage$records <- lapply(
        list_row_coverage$records,
        function(list_record) {
          list_record["variables"] <- list(NULL)
          list_record
        }
      )
    } else {
      list_row_coverage <- coverage(
        input = chr_paths, request = list_rows,
        site_id = site_id, time_id = time_id
      )
    }
    checkmate::assert_data_frame(
      list_row_coverage$invalid, nrows = 0L,
      .var.name = paste0(
        "non-overlapping output rows ",
        "(merge or filter in the source script)"
      )
    )
    list_rows_checked <- plan(list_rows, list_row_coverage)
    checkmate::assert_list(list_rows_checked$missing, len = 0L)
    checkmate::assert_data_frame(list_rows_checked$invalid, nrows = 0L)
    checkmate::assert_true(
      identical(df_before, plan_file_info(df_before$path)),
      .var.name = "output files unchanged during manifest validation"
    )
  }
  # ----------------------------------------------------------------------------
  # Publish only the path list; keep all calculation and data joins in scripts.
  if (!is.null(output)) plan_write_qs(chr_paths, output)
  chr_paths
}
