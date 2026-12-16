################################################################################
# Test task bookkeeping with temporary files and no covariate calculations.
# --- Define the task and output fixtures --------------------------------------
fn_schedule_task <- function(
  chr_version = "v1",
  chr_dates = NULL,
  int_year = 2018L,
  chr_sites = "A"
) {
  list_task <- list(
    sites = data.frame(site_id = chr_sites),
    version = chr_version
  )
  if (is.null(chr_dates)) {
    list_task$years <- int_year
  } else {
    list_task$dates <- chr_dates
  }
  list_task
}
fn_schedule_output <- function(chr_name) {
  writeLines(chr_name, chr_name)
  normalizePath(chr_name, winslash = "/")
}
# --- Keep task paths stable and versions separate -----------------------------
testthat::test_that("task paths use UTC boundaries and reporting years", {
  list_task <- fn_schedule_task(
    chr_dates = c(
      "2018-12-31 22:00:00",
      "2018-12-31 23:00:00"
    )
  )
  testthat::expect_identical(
    beethoven::task_directory("hrrr", list_task),
    "output/train/feat/hrrr/v1/201812312200_201901010000"
  )
  list_task$version <- "v2"
  testthat::expect_identical(
    beethoven::task_directory("hrrr", list_task),
    "output/train/feat/hrrr/v2/201812312200_201901010000"
  )
  testthat::expect_identical(
    beethoven::task_directory("nlcd", fn_schedule_task()),
    "output/train/feat/nlcd/v1/2018"
  )
})
# --- Reuse matching tasks with existing nonempty outputs ----------------------
testthat::test_that("task records distinguish matching and unfinished work", {
  withr::local_dir(withr::local_tempdir())
  list_task <- fn_schedule_task()
  chr_output <- fn_schedule_output("result.txt")
  testthat::expect_null(beethoven::task_read("nlcd", list_task))
  testthat::expect_invisible(
    beethoven::task_save("nlcd", list_task, chr_output)
  )
  testthat::expect_identical(
    beethoven::task_read("nlcd", list_task),
    chr_output
  )
  list_changed <- list_task
  list_changed$sites$site_id <- "B"
  testthat::expect_null(beethoven::task_read("nlcd", list_changed))
  writeLines(character(), chr_output)
  testthat::expect_null(beethoven::task_read("nlcd", list_task))
  unlink(chr_output)
  testthat::expect_null(beethoven::task_read("nlcd", list_task))
})
# --- Replace task metadata while preserving older output files ----------------
testthat::test_that("saving a task replaces its active path record", {
  withr::local_dir(withr::local_tempdir())
  list_task <- fn_schedule_task()
  chr_old <- fn_schedule_output("old.txt")
  chr_new <- fn_schedule_output("new.txt")
  beethoven::task_save("nei", list_task, chr_old)
  beethoven::task_save("nei", list_task, rep(chr_new, 2L))
  testthat::expect_identical(beethoven::task_read("nei", list_task), chr_new)
  testthat::expect_identical(beethoven::source_manifest("nei"), chr_new)
  testthat::expect_identical(readLines(chr_old), "old.txt")
  testthat::expect_identical(readLines(chr_new), "new.txt")
})
# --- Preserve annual results across versions and deduplicate datasets ---------
testthat::test_that("annual manifests retain records from every version", {
  withr::local_dir(withr::local_tempdir())
  chr_baseline <- fn_schedule_output("baseline.txt")
  chr_added <- fn_schedule_output("added.txt")
  beethoven::task_save("tri", fn_schedule_task(int_year = 2018L), chr_baseline)
  beethoven::task_save("tri", fn_schedule_task(int_year = 2019L), chr_baseline)
  beethoven::task_save(
    "tri",
    fn_schedule_task(chr_version = "v2", chr_sites = "B"),
    chr_added
  )
  testthat::expect_setequal(
    beethoven::source_manifest("tri"),
    c(chr_baseline, chr_added)
  )
  testthat::expect_length(beethoven::source_manifest("tri"), 2L)
  testthat::expect_null(beethoven::source_manifest("nlcd"))
})
# --- Regroup tasks when current AQS batch boundaries change -------------------
testthat::test_that("batch manifests regroup tasks across versions", {
  withr::local_dir(withr::local_tempdir())
  chr_old_hours <- sprintf("2018-01-01 %02d:00:00", 0:3)
  chr_new_hours <- sprintf("2018-01-01 %02d:00:00", 4:5)
  chr_old <- fn_schedule_output("previous.txt")
  chr_sites <- fn_schedule_output("added_sites.txt")
  chr_times <- fn_schedule_output("added_times.txt")
  beethoven::task_save(
    "hms",
    fn_schedule_task(chr_dates = chr_old_hours),
    chr_old
  )
  beethoven::task_save(
    "hms",
    fn_schedule_task(
      chr_version = "v2",
      chr_dates = chr_old_hours,
      chr_sites = "B"
    ),
    chr_sites
  )
  beethoven::task_save(
    "hms",
    fn_schedule_task(
      chr_version = "v2",
      chr_dates = chr_new_hours,
      chr_sites = c("A", "B")
    ),
    chr_times
  )
  chr_stamps <- c("201801010000_201801010300", "201801010300_201801010600")
  list_manifest <- beethoven::source_manifest("hms", chr_stamps)
  testthat::expect_identical(names(list_manifest), chr_stamps)
  testthat::expect_setequal(list_manifest[[1L]], c(chr_old, chr_sites))
  testthat::expect_setequal(
    list_manifest[[2L]],
    c(chr_old, chr_sites, chr_times)
  )
  testthat::expect_identical(
    beethoven::source_manifest("geos", chr_stamps),
    stats::setNames(list(NULL, NULL), chr_stamps)
  )
})
