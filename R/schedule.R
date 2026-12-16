################################################################################
# --- Locate a task within its source and output version -----------------------
#' Locate a versioned training covariate task
#'
#' Construct a task directory beneath \code{output/train/feat}, relative to
#' the working directory. Hourly tasks use their first hour and exclusive end
#' hour; annual tasks use their reporting year. No directories are created.
#'
#' @param chr_source Covariate source directory name, such as \code{"hms"}.
#' @param list_task Scheduled task with \code{sites}, \code{version}, and
#'   either \code{dates} or \code{years}. Dates are individual UTC hourly
#'   timestamps in \code{YYYY-MM-DD HH:MM:SS} format, as supplied by the shared
#'   daily/hourly schedule. Years is a single reporting year. Version is a
#'   string such as \code{"v1"}.
#'
#' @return A relative task-directory path.
#' @examples
#' list_task <- list(years = 2018L, sites = data.frame(site_id = "A"),
#'   version = "v1")
#' task_directory("nlcd", list_task)
#' @keywords Utility
#' @export
task_directory <- function(chr_source, list_task) {
  if (is.null(list_task$years)) {
    time_bounds <- as.POSIXct(range(list_task$dates), tz = "UTC")
    time_bounds[2L] <- time_bounds[2L] + 3600
    chr_task <- paste(
      format(time_bounds, "%Y%m%d%H%M", tz = "UTC"),
      collapse = "_"
    )
  } else {
    chr_task <- as.character(list_task$years)
  }
  file.path("output/train/feat", chr_source, list_task$version, chr_task)
}

################################################################################
# --- Reuse a task when its request and files still match ----------------------
#' Read the output paths of a completed training task
#'
#' Read the task record written by \code{task_save()}. Reuse requires an
#' identical task and existing nonempty files. This checks metadata and file
#' presence, without scanning the data for site/time coverage or changed values.
#'
#' @inheritParams task_directory
#'
#' @return Recorded output paths, or \code{NULL} if the record is absent,
#'   the task differs, or a referenced file is missing or empty.
#' @seealso \code{\link{task_save}}, \code{\link{source_manifest}}
#' @keywords Utility
#' @export
task_read <- function(chr_source, list_task) {
  chr_record <- file.path(
    task_directory(chr_source, list_task),
    sprintf("list_train_feat_%s_task_sptmpl.qs", chr_source)
  )
  if (!file.exists(chr_record)) {
    return(NULL)
  }
  list_record <- qs2::qs_read(chr_record)
  if (
    !identical(list_record$task, list_task) ||
      !all(file.exists(list_record$files)) ||
      !all(file.info(list_record$files)$size > 0)
  ) {
    return(NULL)
  }
  list_record$files
}

################################################################################
# --- Persist the files produced by a completed task ---------------------------
#' Save the output paths of a completed training task
#'
#' Record a finished task and its unique absolute file paths in
#' \code{list_train_feat_<source>_task_sptmpl.qs} inside the task directory.
#' Call after the source script has written its final outputs. This function
#' records paths without calculating covariates or validating their contents.
#' Repeating the save replaces the task record, leaving data files untouched.
#'
#' @inheritParams task_directory
#' @param chr_files Existing output files produced by the task. Expand dataset
#'   directories to their individual files before saving the record.
#'
#' @return Invisibly, the unique absolute output paths recorded for the task.
#' @seealso \code{\link{task_read}}, \code{\link{source_manifest}}
#' @keywords Utility
#' @export
task_save <- function(chr_source, list_task, chr_files) {
  chr_directory <- task_directory(chr_source, list_task)
  dir.create(chr_directory, recursive = TRUE, showWarnings = FALSE)
  list_record <- list(
    task = list_task,
    files = unique(normalizePath(chr_files, winslash = "/", mustWork = TRUE))
  )
  chr_record <- file.path(
    chr_directory,
    sprintf("list_train_feat_%s_task_sptmpl.qs", chr_source)
  )
  chr_temporary <- tempfile("task_", tmpdir = chr_directory)
  qs2::qs_save(list_record, chr_temporary)
  file.rename(chr_temporary, chr_record)
  invisible(list_record$files)
}

################################################################################
# --- Assemble completed task paths across output versions ---------------------
#' Collect a cumulative training covariate manifest
#'
#' Read task records beneath \code{output/train/feat/<source>} and collect
#' their recorded output paths across versions. Annual sources use a flat
#' path vector. Hourly/daily sources group paths by overlap with the supplied
#' current AQS batches. One file may appear in several batches if its recorded
#' time span crosses their boundaries. The consumer joins to the requested rows.
#'
#' @inheritParams task_directory
#' @param chr_feat_stamp_tmpl Optional character vector of current batch labels
#'   in \code{YYYYMMDDHHMM_YYYYMMDDHHMM} format. The start is inclusive and
#'   the end exclusive. \code{NULL} collects annual paths without grouping.
#'
#' @return Unique recorded file paths, or a named list of path vectors when
#'   batch labels are supplied. With no records, the flat result is \code{NULL}
#'   and each requested batch has a \code{NULL} entry. This function does not
#'   write the manifest or validate output contents and file freshness.
#' @seealso \code{\link{task_save}}, \code{\link{task_read}}
#' @keywords Utility
#' @export
source_manifest <- function(chr_source, chr_feat_stamp_tmpl = NULL) {
  chr_records <- list.files(
    file.path("output/train/feat", chr_source),
    pattern = sprintf("^list_train_feat_%s_task_sptmpl\\.qs$", chr_source),
    recursive = TRUE,
    full.names = TRUE
  )
  list_records <- lapply(chr_records, qs2::qs_read)
  if (is.null(chr_feat_stamp_tmpl)) {
    return(unique(unlist(
      lapply(list_records, `[[`, "files"),
      use.names = FALSE
    )))
  }
  chr_first <- vapply(
    list_records,
    function(list_record) {
      min(list_record$task$dates)
    },
    character(1L)
  )
  chr_last <- vapply(
    list_records,
    function(list_record) {
      max(list_record$task$dates)
    },
    character(1L)
  )
  list_manifest <- lapply(chr_feat_stamp_tmpl, function(chr_stamp) {
    chr_bounds <- format(
      as.POSIXct(
        strsplit(chr_stamp, "_", fixed = TRUE)[[1L]],
        format = "%Y%m%d%H%M",
        tz = "UTC"
      ),
      "%Y-%m-%d %H:%M:%S",
      tz = "UTC"
    )
    lgl_overlap <- chr_first < chr_bounds[2L] & chr_last >= chr_bounds[1L]
    chr_files <- unique(unlist(
      lapply(list_records[lgl_overlap], `[[`, "files"),
      use.names = FALSE
    ))
    chr_files
  })
  names(list_manifest) <- chr_feat_stamp_tmpl
  list_manifest
}
