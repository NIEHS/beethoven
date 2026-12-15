################################################################################
#' Validate and record a completed covariate calculation
#'
#' Call after the source script has finished writing its output files. The
#' function verifies every requested site, period, and variable before saving
#' completion metadata. It does not execute calculations or modify Parquet data.
#'
#' @param request The completed calculation request accepted by plan(). Use the
#'   sites, settings, source version, and periods actually used in calculation.
#' @param input Written Parquet files, dataset directories, or QS path manifests
#'   accepted by coverage(). Each new task should have distinct output paths.
#' @param output Directory for coverage_*.qs completion records.
#' @param site_id Site key column in the output files.
#' @param time_id Temporal key column; NULL uses the coverage() defaults.
#'
#' @return Invisibly, the absolute path to a completion record readable by
#'   plan() and manifest(). Its name identifies the normalized task. Repeating
#'   an unchanged commit reuses that record; a validated replacement for
#'   the same task replaces its metadata atomically. Incomplete output never
#'   replaces a previously valid record. File size and modification time are
#'   checked on reuse; committed data files should remain unchanged.
#' @export
commit <- function(
  request,
  input,
  output,
  site_id = "site_id",
  time_id = NULL
) {
  # ----------------------------------------------------------------------------
  # Validate the completed task and metadata destination
  # before writing anything.
  list_request <- plan_normalize(request)$request
  checkmate::assert_data_frame(list_request$sites, min.rows = 1L)
  checkmate::assert_string(output, min.chars = 1L)
  if (file.exists(output)) {
    checkmate::assert_directory_exists(output)
  }
  list_coverage <- coverage(
    input = input,
    request = list_request,
    site_id = site_id,
    time_id = time_id
  )
  checkmate::assert_data_frame(
    list_coverage$invalid,
    nrows = 0L,
    .var.name = "written outputs without invalid or unreadable files"
  )
  list_plan <- plan(list_request, list_coverage)
  checkmate::assert_list(
    list_plan$missing,
    len = 0L,
    .var.name = paste0(
      "written outputs covering every requested ",
      "site, period, and variable"
    )
  )
  checkmate::assert_data_frame(list_plan$invalid, nrows = 0L)
  # ----------------------------------------------------------------------------
  # Store original provenance, actual file paths, and their validated identity.
  chr_paths <- sort(unique(unlist(
    lapply(
      list_plan$reuse,
      function(list_record) list_record$paths
    ),
    use.names = FALSE
  )))
  checkmate::assert_character(chr_paths, min.len = 1L, any.missing = FALSE)
  checkmate::assert_true(
    plan_files_current(list(
      paths = chr_paths,
      files = list_coverage$files
    )),
    .var.name = "output files unchanged since validation"
  )
  list_record <- list(
    version = 1L,
    request = list_request,
    paths = chr_paths,
    keys = list(site_id = site_id, time_id = time_id),
    files = plan_file_info(chr_paths),
    complete = TRUE
  )
  # ----------------------------------------------------------------------------
  # Give each task a stable identity without hashing the covariate data itself.
  chr_identity <- tempfile("coverage-task-", fileext = ".bin")
  on.exit(unlink(chr_identity), add = TRUE)
  writeBin(serialize(list_request, NULL, version = 2L), chr_identity)
  chr_id <- unname(tools::md5sum(chr_identity))
  checkmate::assert_string(chr_id, pattern = "^[a-f0-9]{32}$")
  chr_record <- file.path(output, paste0("coverage_", chr_id, ".qs"))
  if (file.exists(chr_record)) {
    obj_previous <- tryCatch(
      qs2::qs_read(chr_record),
      error = function(cnd_error) NULL
    )
    if (identical(obj_previous, list_record)) {
      return(invisible(normalizePath(chr_record, mustWork = TRUE)))
    }
  }
  # ----------------------------------------------------------------------------
  # Publish metadata only after validation;
  # unfinished temporary files stay hidden.
  chr_record <- plan_write_qs(list_record, chr_record)
  invisible(chr_record)
}
################################################################################
# Publish a QS record or path manifest with a same-directory atomic rename.
plan_write_qs <- function(obj_value, chr_output) {
  # ----------------------------------------------------------------------------
  # Prepare the parent directory while protecting the previous published file.
  checkmate::assert_string(chr_output, min.chars = 1L, pattern = "\\.qs$")
  checkmate::assert_false(dir.exists(chr_output))
  chr_directory <- dirname(chr_output)
  if (!dir.exists(chr_directory)) {
    dir.create(chr_directory, recursive = TRUE)
  }
  checkmate::assert_directory_exists(chr_directory)
  chr_output <- file.path(
    normalizePath(chr_directory, mustWork = TRUE),
    basename(chr_output)
  )
  chr_temporary <- tempfile(
    ".pending-",
    tmpdir = dirname(chr_output),
    fileext = ".tmp"
  )
  on.exit(unlink(chr_temporary), add = TRUE)
  # ----------------------------------------------------------------------------
  # A failed serialization or rename leaves any existing destination intact.
  qs2::qs_save(obj_value, chr_temporary)
  checkmate::assert_true(
    file.rename(chr_temporary, chr_output),
    .var.name = "atomic publication of the QS file"
  )
  chr_output
}
