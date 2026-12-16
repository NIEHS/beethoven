################################################################################
# Unit tests for Spark-enabled prediction.
# Primary files: R/spark.R

################################################################################
testthat::test_that("predict_xgb_spark", {
  db_input <- list.files(
    testthat::test_path("..", "testdata", "fit", "parquet"),
    full.names = TRUE
  )
  df_params <- readRDS(testthat::test_path(
    "..",
    "testdata",
    "fit",
    "df_params.rds"
  ))
  list_fit_args <- readRDS(testthat::test_path(
    "..",
    "testdata",
    "fit",
    "list_fit_args.rds"
  ))
  list_cv_idx <- readRDS(testthat::test_path(
    "..",
    "testdata",
    "fit",
    "list_cv_idx.rds"
  ))
  df_grid <- readRDS(testthat::test_path(
    "..",
    "testdata",
    "predict",
    "df_grid.rds"
  ))
  chr_grid <- testthat::test_path(
    "..",
    "testdata",
    "predict",
    "grid-reordered.parquet"
  )
  chr_grid_ordered <- testthat::test_path(
    "..",
    "testdata",
    "predict",
    "grid-ordered.parquet"
  )
  chr_test_dir <- withr::local_tempdir(
    pattern = "spark-predict-",
    tmpdir = normalizePath(testthat::test_path(".."), mustWork = TRUE)
  )
  chr_workspace <- file.path(chr_test_dir, "workspace")
  chr_master <- chr_test_master
  chr_home <- chr_test_home

  # Exercise a manifest spanning multiple files with interleaved site-hours.
  df_grid_reordered <- arrow::read_parquet(chr_grid)
  chr_grid_parts <- file.path(chr_test_dir, paste0("grid-", 1:3, ".parquet"))
  for (i in seq_along(chr_grid_parts)) {
    arrow::write_parquet(
      df_grid_reordered[seq(i, nrow(df_grid_reordered), by = 3L), ],
      chr_grid_parts[[i]]
    )
  }

  # Fit two folds per repeat; prediction must average both saved boosters.
  list_fit <- beethoven::fit_xgb_spark(
    master = chr_master,
    home = chr_home,
    workspace = chr_workspace,
    input = db_input,
    pred = file.path(chr_test_dir, "oof"),
    model = file.path(chr_test_dir, "models"),
    rset = list(list_cv_idx[[1]][1:2], list_cv_idx[[2]][1:2]),
    xvar = list_fit_args$xvar,
    yvar = list_fit_args$yvar,
    dvar = list_fit_args$dvar,
    stage = list_fit_args$stage,
    params = df_params
  )

  con_pred <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
  withr::defer(DBI::dbDisconnect(con_pred, shutdown = TRUE))

  # Prediction must ignore the training-row limit and process the full grid.
  withr::local_envvar(c(XGB_MAX_ROWS = "7"))
  chr_pred <- file.path(chr_test_dir, "pred")
  db_pred <- beethoven:::predict_xgb_spark(
    master = chr_master,
    home = chr_home,
    workspace = chr_workspace,
    input = chr_grid_parts,
    models = list_fit$model,
    pred = chr_pred
  )

  # Return prediction part paths as a character vector.
  testthat::expect_type(db_pred, "character")
  # Return at least one part without assuming a Spark partition count.
  testthat::expect_gt(length(db_pred), 0L)
  # Return each Parquet part only once.
  testthat::expect_identical(anyDuplicated(db_pred), 0L)
  # Leave every returned part readable after disconnecting from Spark.
  testthat::expect_true(all(file.exists(db_pred)))
  # Write nonempty Parquet files.
  testthat::expect_true(all(file.info(db_pred)$size > 0))
  # Return all parts from the requested output directory.
  testthat::expect_setequal(
    db_pred,
    list.files(
      chr_pred,
      pattern = "\\.parquet$",
      recursive = TRUE,
      full.names = TRUE
    )
  )

  df_pred <- DBI::dbGetQuery(
    con_pred,
    paste0(
      "SELECT * FROM read_parquet([",
      paste(DBI::dbQuoteString(con_pred, db_pred), collapse = ", "),
      "]) ORDER BY site_id, time"
    )
  )

  # Return identifiers and the two named predictions, without a response column.
  testthat::expect_named(
    df_pred,
    c(
      "site_id",
      "time",
      "lon",
      "lat",
      "base_001",
      "base_002"
    )
  )
  # Predict the complete grid despite XGB_MAX_ROWS being set to seven.
  testthat::expect_equal(nrow(df_pred), 2400L)
  # Keep every grid observation unique across files and learners.
  testthat::expect_identical(anyDuplicated(df_pred[c("site_id", "time")]), 0L)
  # Return no missing identifiers or predictions.
  testthat::expect_false(anyNA(df_pred))
  # Preserve new grid identifiers rather than substituting training site IDs.
  testthat::expect_identical(df_pred$site_id, df_grid$site_id)
  # Preserve each grid timestamp independently of display timezone.
  testthat::expect_identical(as.numeric(df_pred$time), as.numeric(df_grid$time))
  # Preserve longitude alignment across learners.
  testthat::expect_equal(df_pred$lon, df_grid$lon)
  # Preserve latitude alignment across learners.
  testthat::expect_equal(df_pred$lat, df_grid$lat)
  # Store the first repeat's predictions as doubles.
  testthat::expect_type(df_pred$base_001, "double")
  # Store the second repeat's predictions as doubles.
  testthat::expect_type(df_pred$base_002, "double")
  # Return finite predictions for the first repeat.
  testthat::expect_true(all(is.finite(df_pred$base_001)))
  # Return finite predictions for the second repeat.
  testthat::expect_true(all(is.finite(df_pred$base_002)))

  list_fold_1 <- list_fit$model
  list_fold_1$index <- list_fold_1$index[
    list_fold_1$index$fold == 1L,
    ,
    drop = FALSE
  ]
  list_fold_2 <- list_fit$model
  list_fold_2$index <- list_fold_2$index[
    list_fold_2$index$fold == 2L,
    ,
    drop = FALSE
  ]
  db_fold_1 <- beethoven:::predict_xgb_spark(
    master = chr_master,
    home = chr_home,
    workspace = chr_workspace,
    input = chr_grid_ordered,
    models = list_fold_1,
    pred = file.path(chr_test_dir, "fold-1")
  )

  db_fold_2 <- beethoven:::predict_xgb_spark(
    master = chr_master,
    home = chr_home,
    workspace = chr_workspace,
    input = chr_grid_ordered,
    models = list_fold_2,
    pred = file.path(chr_test_dir, "fold-2")
  )

  df_fold_1 <- DBI::dbGetQuery(
    con_pred,
    paste0(
      "SELECT * FROM read_parquet([",
      paste(DBI::dbQuoteString(con_pred, db_fold_1), collapse = ", "),
      "]) ORDER BY site_id, time"
    )
  )

  df_fold_2 <- DBI::dbGetQuery(
    con_pred,
    paste0(
      "SELECT * FROM read_parquet([",
      paste(DBI::dbQuoteString(con_pred, db_fold_2), collapse = ", "),
      "]) ORDER BY site_id, time"
    )
  )

  # Align the first-fold reference predictions with the combined output.
  testthat::expect_identical(
    df_fold_1[c("site_id", "time")],
    df_pred[c("site_id", "time")]
  )
  # Align the second-fold reference predictions with the combined output.
  testthat::expect_identical(
    df_fold_2[c("site_id", "time")],
    df_pred[c("site_id", "time")]
  )
  # Average both fold predictions for repeat 1 using the saved feature order.
  testthat::expect_equal(
    df_pred$base_001,
    (df_fold_1$base_001 + df_fold_2$base_001) / 2,
    tolerance = 1e-7
  )
  # Average both fold predictions for repeat 2 using the saved feature order.
  testthat::expect_equal(
    df_pred$base_002,
    (df_fold_1$base_002 + df_fold_2$base_002) / 2,
    tolerance = 1e-7
  )
})

################################################################################
testthat::test_that("predict_xgb_spark failures", {
  db_input <- list.files(
    testthat::test_path("..", "testdata", "fit", "parquet"),
    full.names = TRUE
  )
  df_params <- readRDS(testthat::test_path(
    "..",
    "testdata",
    "fit",
    "df_params.rds"
  ))
  list_fit_args <- readRDS(testthat::test_path(
    "..",
    "testdata",
    "fit",
    "list_fit_args.rds"
  ))
  list_cv_idx <- readRDS(testthat::test_path(
    "..",
    "testdata",
    "fit",
    "list_cv_idx.rds"
  ))
  chr_test_dir <- withr::local_tempdir(
    pattern = "spark-predict-",
    tmpdir = normalizePath(testthat::test_path(".."), mustWork = TRUE)
  )
  chr_workspace <- file.path(chr_test_dir, "workspace")
  chr_master <- chr_test_master
  chr_home <- chr_test_home

  # Generate one real booster for all model-metadata and file-failure cases.
  list_fit <- beethoven::fit_xgb_spark(
    master = chr_master,
    home = chr_home,
    workspace = chr_workspace,
    input = db_input,
    pred = file.path(chr_test_dir, "oof"),
    model = file.path(chr_test_dir, "models"),
    rset = list(list_cv_idx[[1]][1]),
    xvar = list_fit_args$xvar,
    yvar = list_fit_args$yvar,
    dvar = list_fit_args$dvar,
    stage = list_fit_args$stage,
    params = df_params[1, , drop = FALSE]
  )

  chr_pred <- file.path(chr_test_dir, "pred")
  chr_corrupt_model <- file.path(chr_test_dir, "corrupt.ubj")
  writeBin(
    readBin(list_fit$model$index$path[1], what = "raw", n = 16L),
    chr_corrupt_model
  )

  list_bad_models <- list_fit$model
  list_bad_models$index$rset <- NULL
  # Reject a model index missing its repeat identifiers.
  testthat::expect_error(
    beethoven:::predict_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      input = db_input,
      models = list_bad_models,
      pred = chr_pred
    ),
    regexp = "group length is 0"
  )

  list_bad_models <- list_fit$model
  list_bad_models$xvar[1] <- "missing_predictor"
  # Reject model metadata naming a predictor absent from the input.
  testthat::expect_error(
    beethoven:::predict_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      input = db_input,
      models = list_bad_models,
      pred = chr_pred
    ),
    regexp = "UNRESOLVED_COLUMN"
  )

  list_bad_models <- list_fit$model
  list_bad_models$index$path[1] <- file.path(chr_test_dir, "missing.ubj")
  # Reject an indexed booster file that does not exist.
  testthat::expect_error(
    beethoven:::predict_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      input = db_input,
      models = list_bad_models,
      pred = chr_pred
    ),
    regexp = "missing[.]ubj"
  )

  list_bad_models <- list_fit$model
  list_bad_models$index$path[1] <- chr_corrupt_model
  # Reject a truncated native booster instead of producing predictions.
  testthat::expect_error(
    beethoven:::predict_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      input = db_input,
      models = list_bad_models,
      pred = chr_pred
    ),
    regexp = "Json|JSON|Unknown construct|Expecting|str_.size"
  )

  list_bad_models <- list_fit$model
  list_bad_models$xvar <- c(list_bad_models$xvar, "lon")
  # Reject feature vectors wider than those used to train the booster.
  testthat::expect_error(
    beethoven:::predict_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      input = db_input,
      models = list_bad_models,
      pred = chr_pred
    ),
    regexp = "num_feature|Number of columns|number of features"
  )
})

################################################################################
