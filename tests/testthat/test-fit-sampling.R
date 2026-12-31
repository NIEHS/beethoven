################################################################################
# Tests for training-only sampling in Spark-enabled XGBoost fitting.
################################################################################
testthat::test_that("fit_xgb_spark rejects invalid training fractions", {
  # ----------------------------------------------------------------------------
  # Reject invalid fractions before reading data or connecting to Spark.
  for (num_fraction in list(0, -0.1, 1.1, NA_real_, Inf, c(0.2, 0.5), "0.2")) {
    testthat::expect_error(
      beethoven::fit_xgb_spark(
        master = chr_test_master,
        home = chr_test_home,
        workspace = tempdir(),
        fraction = num_fraction
      ),
      "fraction"
    )
  }
})
################################################################################
testthat::test_that("fit_xgb_spark samples training and retains assessment", {
  # ----------------------------------------------------------------------------
  # Use two identical candidates on the same fold to compare sampled fitting.
  db_input <- list.files(
    testthat::test_path("..", "testdata", "fit", "parquet"),
    full.names = TRUE
  )
  list_fit_args <- readRDS(testthat::test_path(
    "..", "testdata", "fit", "list_fit_args.rds"
  ))
  list_cv_idx <- readRDS(testthat::test_path(
    "..", "testdata", "fit", "list_cv_idx.rds"
  ))
  df_params <- readRDS(testthat::test_path(
    "..", "testdata", "fit", "df_params.rds"
  ))
  df_input <- readRDS(testthat::test_path(
    "..", "testdata", "shared", "df_spark_sptmpl.rds"
  ))
  chr_test_dir <- withr::local_tempdir(
    pattern = "spark-fit-sampling-",
    tmpdir = normalizePath(testthat::test_path(".."), mustWork = TRUE)
  )
  withr::local_envvar(c(
    XGB_SEED = "20260904",
    XGB_NUM_WORKERS = "1",
    XGBOOST_JARS = normalizePath(chr_test_xgboost_jars, mustWork = TRUE)
  ))
  # ----------------------------------------------------------------------------
  # Fit only 20% of analysis rows while retaining every assessment row.
  list_fit <- beethoven::fit_xgb_spark(
    master = chr_test_master,
    home = chr_test_home,
    workspace = file.path(chr_test_dir, "workspace"),
    input = db_input,
    pred = file.path(chr_test_dir, "pred"),
    model = file.path(chr_test_dir, "model"),
    rset = rep(list(list_cv_idx[[1L]][1L]), 2L),
    xvar = list_fit_args$xvar,
    yvar = list_fit_args$yvar,
    dvar = list_fit_args$dvar,
    params = df_params[c(1L, 1L), ],
    fraction = 0.2
  )
  # Record the requested fraction and seed for subsequent inspection.
  testthat::expect_identical(list_fit$model$fraction, 0.2)
  testthat::expect_equal(list_fit$model$train_seed, 20260904L)
  # Both candidates must receive the same number of training rows.
  testthat::expect_equal(
    list_fit$model$index$n_train[1L],
    list_fit$model$index$n_train[2L]
  )
  # Sampling is approximate; the selected count should be near 20% of 1920.
  testthat::expect_true(all(list_fit$model$index$n_train > 1920 * 0.15))
  testthat::expect_true(all(list_fit$model$index$n_train < 1920 * 0.25))
  # ----------------------------------------------------------------------------
  # Read final predictions and verify full assessment coverage and scoring.
  db_pred <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
  withr::defer(DBI::dbDisconnect(db_pred, shutdown = TRUE))
  df_pred <- DBI::dbGetQuery(db_pred, paste0(
    "SELECT * FROM read_parquet([",
    paste(DBI::dbQuoteString(db_pred, list_fit$pred), collapse = ", "),
    "]) ORDER BY site_id, time"
  ))
  df_assessment <- df_input[
    df_input$site_id %in% list_cv_idx[[1L]][[1L]]$assessment,
  ]
  df_assessment <- df_assessment[
    order(df_assessment$site_id, df_assessment$time),
  ]
  # Retain the complete 20-site by 24-hour assessment set.
  testthat::expect_equal(nrow(df_pred), 480L)
  testthat::expect_identical(df_pred$site_id, df_assessment$site_id)
  testthat::expect_equal(
    as.numeric(df_pred$time),
    as.numeric(df_assessment$time)
  )
  testthat::expect_false(anyNA(df_pred))
  # Identical candidates on the same sampled rows yield matching predictions.
  testthat::expect_equal(df_pred$base_001, df_pred$base_002)
  # Reported MAE uses all assessment predictions from the sampled fits.
  testthat::expect_equal(
    list_fit$eval$value[list_fit$eval$metric == "mae"],
    rep(mean(abs(df_pred$base_001 - df_pred$Sample_Measurement)), 2L),
    tolerance = 1e-7
  )
})
