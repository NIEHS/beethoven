################################################################################
# Test covariates retained in fitted and predicted XGBoost outputs.

################################################################################
testthat::test_that("passthrough covariates survive fitting and prediction", {
  db_input <- list.files(
    testthat::test_path("..", "testdata", "fit", "parquet"),
    full.names = TRUE
  )
  list_args <- readRDS(testthat::test_path(
    "..",
    "testdata",
    "fit",
    "list_fit_args.rds"
  ))
  list_cv <- readRDS(testthat::test_path(
    "..",
    "testdata",
    "fit",
    "list_cv_idx.rds"
  ))
  df_params <- readRDS(testthat::test_path(
    "..",
    "testdata",
    "fit",
    "df_params.rds"
  ))
  chr_grid <- testthat::test_path(
    "..",
    "testdata",
    "predict",
    "grid-reordered.parquet"
  )
  chr_passthrough <- c("humid", "temp")
  chr_check <- c("site_id", "time", chr_passthrough)
  chr_test_dir <- withr::local_tempdir(
    pattern = "spark-passthrough-",
    tmpdir = normalizePath(testthat::test_path(".."), mustWork = TRUE)
  )
  con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE))
  read_predictions <- function(paths) {
    DBI::dbGetQuery(
      con,
      paste0(
        "SELECT * FROM read_parquet([",
        paste(DBI::dbQuoteString(con, paths), collapse = ", "),
        "]) ORDER BY site_id, time"
      )
    )
  }

  # Fit one fold with two rounds, requesting a subset in a different order.
  list_fit <- beethoven::fit_xgb_spark(
    master = chr_test_master,
    home = chr_test_home,
    workspace = file.path(chr_test_dir, "workspace"),
    input = db_input,
    pred = file.path(chr_test_dir, "oof"),
    model = file.path(chr_test_dir, "models"),
    rset = list(list_cv[[1]][1]),
    xvar = list_args$xvar,
    yvar = list_args$yvar,
    dvar = list_args$dvar,
    params = df_params[1, , drop = FALSE],
    passthrough = chr_passthrough
  )
  testthat::expect_identical(list_fit$model$passthrough, chr_passthrough)
  df_oof <- read_predictions(list_fit$pred)
  df_input <- read_predictions(db_input)
  df_expected <- df_input[
    df_input$site_id %in% list_cv[[1]][[1]]$assessment,
    chr_check
  ]
  rownames(df_expected) <- NULL
  # Retain only the requested covariates, in order and on the correct rows.
  testthat::expect_identical(
    intersect(names(df_oof), list_args$xvar),
    chr_passthrough
  )
  testthat::expect_equal(df_oof[chr_check], df_expected)

  # Omitting passthrough must inherit the saved base-model selection.
  db_pred <- beethoven:::predict_xgb_spark(
    master = chr_test_master,
    home = chr_test_home,
    workspace = file.path(chr_test_dir, "workspace"),
    input = chr_grid,
    models = list_fit$model,
    pred = file.path(chr_test_dir, "grid")
  )
  df_pred <- read_predictions(db_pred)
  df_grid <- read_predictions(chr_grid)
  testthat::expect_identical(
    intersect(names(df_pred), list_args$xvar),
    chr_passthrough
  )
  testthat::expect_equal(df_pred[chr_check], df_grid[chr_check])

  # Explicit NULL must omit covariates even when metadata requests them.
  db_without <- beethoven:::predict_xgb_spark(
    master = chr_test_master,
    home = chr_test_home,
    workspace = file.path(chr_test_dir, "workspace"),
    input = chr_grid,
    models = list_fit$model,
    pred = file.path(chr_test_dir, "grid-without"),
    passthrough = NULL
  )
  testthat::expect_length(
    intersect(names(read_predictions(db_without)), list_args$xvar),
    0L
  )
})
