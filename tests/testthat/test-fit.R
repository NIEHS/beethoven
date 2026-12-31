################################################################################
# Unit tests for Spark-enabled XGBoost fitting.
# Primary files: R/spark.R

################################################################################
testthat::test_that("fit_xgb_spark", {
  # ----------------------------------------------------------------------------
  # Import fixture data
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
  # ----------------------------------------------------------------------------
  # Spark executors and the driver must share the output filesystem.
  # Keep temporary outputs beside the tests, rather than in node-local /tmp.
  chr_test_dir <- withr::local_tempdir(
    pattern = "spark-fit-",
    tmpdir = normalizePath(testthat::test_path(".."), mustWork = TRUE)
  )
  chr_model <- file.path(chr_test_dir, "model")
  chr_pred <- file.path(chr_test_dir, "pred")
  chr_workspace <- file.path(chr_test_dir, "workspace")
  # ----------------------------------------------------------------------------
  # Set Spark cluster settings.
  chr_master <- chr_test_master
  chr_home <- chr_test_home
  # ----------------------------------------------------------------------------
  # Stop at the original Spark error if model fitting fails.
  list_base_xgb_fit <- beethoven::fit_xgb_spark(
    master = chr_master,
    home = chr_home,
    workspace = chr_workspace,
    database = "duckdb",
    input = db_input,
    pred = chr_pred,
    model = chr_model,
    rset = list_cv_idx,
    xvar = list_fit_args$xvar,
    yvar = list_fit_args$yvar,
    dvar = list_fit_args$dvar,
    stage = list_fit_args$stage,
    params = df_params
  )
  # ----------------------------------------------------------------------------
  # !!! Output checks. !!!
  # Return the documented top-level list.
  testthat::expect_type(list_base_xgb_fit, "list")
  # Return predictions, evaluation results, and model metadata without extras.
  testthat::expect_named(list_base_xgb_fit, c("pred", "eval", "model"))

  # Return prediction paths as a character vector.
  testthat::expect_type(list_base_xgb_fit$pred, "character")
  # Return at least one Parquet part, regardless of Spark partition count.
  testthat::expect_gt(length(list_base_xgb_fit$pred), 0L)
  # Do not return missing prediction paths.
  testthat::expect_false(anyNA(list_base_xgb_fit$pred))
  # Return each prediction part only once.
  testthat::expect_identical(anyDuplicated(list_base_xgb_fit$pred), 0L)
  # Every returned prediction file must exist after Spark disconnects.
  testthat::expect_true(all(file.exists(list_base_xgb_fit$pred)))
  # Every returned prediction file must contain data or Parquet metadata.
  testthat::expect_true(all(file.info(list_base_xgb_fit$pred)$size > 0))
  # Return all final Parquet parts and no intermediate model predictions.
  testthat::expect_setequal(
    list_base_xgb_fit$pred,
    list.files(
      chr_pred,
      pattern = "\\.parquet$",
      recursive = TRUE,
      full.names = TRUE
    )
  )

  df_input <- readRDS(testthat::test_path(
    "..",
    "testdata",
    "shared",
    "df_spark_sptmpl.rds"
  ))
  df_input <- df_input[order(df_input$site_id, df_input$time), ]
  # Read Spark's ZSTD-compressed Parquet parts with DuckDB.
  con_pred <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
  withr::defer(DBI::dbDisconnect(con_pred, shutdown = TRUE))
  df_pred <- DBI::dbGetQuery(
    con_pred,
    paste0(
      "SELECT * FROM read_parquet([",
      paste(
        DBI::dbQuoteString(con_pred, list_base_xgb_fit$pred),
        collapse = ", "
      ),
      "])"
    )
  )
  df_pred <- df_pred[order(df_pred$site_id, df_pred$time), ]

  # Save only identifiers, the response, and one prediction column per model.
  testthat::expect_named(
    df_pred,
    c(
      "site_id",
      "time",
      "lon",
      "lat",
      "Sample_Measurement",
      "base_001",
      "base_002"
    )
  )
  # Predict all 100 sites across all 24 hours.
  testthat::expect_equal(nrow(df_pred), 2400L)
  # Preserve all 100 distinct site identifiers.
  testthat::expect_length(unique(df_pred$site_id), 100L)
  # Preserve all 24 distinct hourly timestamps.
  testthat::expect_length(unique(df_pred$time), 24L)
  # Do not duplicate observations when joining the model predictions.
  testthat::expect_identical(anyDuplicated(df_pred[c("site_id", "time")]), 0L)
  # Do not introduce missing identifiers, responses, or predictions.
  testthat::expect_false(anyNA(df_pred))
  # Preserve site identifiers in the same order as the sorted input.
  testthat::expect_identical(df_pred$site_id, df_input$site_id)
  # Preserve timestamps as datetime values.
  testthat::expect_s3_class(df_pred$time, "POSIXct")
  # Preserve each observation's instant independently of display timezone.
  testthat::expect_identical(
    as.numeric(df_pred$time),
    as.numeric(df_input$time)
  )
  # Preserve longitude for every observation.
  testthat::expect_equal(df_pred$lon, df_input$lon, tolerance = 1e-10)
  # Preserve latitude for every observation.
  testthat::expect_equal(df_pred$lat, df_input$lat, tolerance = 1e-10)
  # Preserve the original response values and their observation alignment.
  testthat::expect_equal(
    df_pred$Sample_Measurement,
    df_input$Sample_Measurement,
    tolerance = 1e-10
  )
  # Store model 1 predictions as doubles.
  testthat::expect_type(df_pred$base_001, "double")
  # Store model 2 predictions as doubles.
  testthat::expect_type(df_pred$base_002, "double")
  # Model 1 must predict a finite value for every observation.
  testthat::expect_true(all(is.finite(df_pred$base_001)))
  # Model 2 must predict a finite value for every observation.
  testthat::expect_true(all(is.finite(df_pred$base_002)))
  # Model 1 must learn varying predictions from this nonconstant fixture.
  testthat::expect_gt(length(unique(df_pred$base_001)), 1L)
  # Model 2 must learn varying predictions from this nonconstant fixture.
  testthat::expect_gt(length(unique(df_pred$base_002)), 1L)

  df_eval <- list_base_xgb_fit$eval

  # Return evaluation results as a data frame.
  testthat::expect_s3_class(df_eval, "data.frame")
  # Return the documented metrics, hyperparameters, and elapsed fitting time.
  testthat::expect_named(
    df_eval,
    c(
      "rset",
      "fold",
      "metric",
      "value",
      "num_round",
      "max_depth",
      "eta",
      "min_child_weight",
      "subsample",
      "colsample_bytree",
      "lambda",
      "time"
    )
  )
  # Report four metrics for each of the ten fitted fold models.
  testthat::expect_equal(nrow(df_eval), 40L)
  # Do not omit any evaluation values or hyperparameters.
  testthat::expect_false(anyNA(df_eval))
  # Report each model/fold/metric combination exactly once.
  testthat::expect_identical(
    anyDuplicated(df_eval[c("rset", "fold", "metric")]),
    0L
  )
  # Associate the first and second sets of 20 metric rows with their models.
  testthat::expect_identical(df_eval$rset, rep(c("001", "002"), each = 20L))
  # Report all five folds in order for both models.
  testthat::expect_identical(
    df_eval$fold,
    rep(rep(c("01", "02", "03", "04", "05"), each = 4L), 2L)
  )
  # Report the four default metrics in their documented order for every fold.
  testthat::expect_identical(
    df_eval$metric,
    rep(c("rmse", "mse", "r2", "mae"), 10L)
  )
  # Return metric values as doubles.
  testthat::expect_type(df_eval$value, "double")
  # Every reported metric must be finite for this complete fixture.
  testthat::expect_true(all(is.finite(df_eval$value)))
  # Return elapsed fitting times as doubles.
  testthat::expect_type(df_eval$time, "double")
  # Every elapsed fitting time must be finite.
  testthat::expect_true(all(is.finite(df_eval$time)))
  # Elapsed fitting times must not be negative.
  testthat::expect_true(all(df_eval$time >= 0))
  # Record each model's requested number of boosting rounds.
  testthat::expect_equal(
    df_eval$num_round,
    rep(df_params$num_round, each = 20L)
  )
  # Record each model's requested maximum tree depth.
  testthat::expect_equal(
    df_eval$max_depth,
    rep(df_params$max_depth, each = 20L)
  )
  # Record each model's requested learning rate.
  testthat::expect_equal(df_eval$eta, rep(df_params$eta, each = 20L))
  # Record each model's requested minimum child weight.
  testthat::expect_equal(
    df_eval$min_child_weight,
    rep(df_params$min_child_weight, each = 20L)
  )
  # Record each model's requested row-sampling fraction.
  testthat::expect_equal(
    df_eval$subsample,
    rep(df_params$subsample, each = 20L)
  )
  # Record each model's requested column-sampling fraction.
  testthat::expect_equal(
    df_eval$colsample_bytree,
    rep(df_params$colsample_bytree, each = 20L)
  )
  # Record each model's requested L2 regularization.
  testthat::expect_equal(df_eval$lambda, rep(df_params$lambda, each = 20L))

  num_rmse <- df_eval$value[df_eval$metric == "rmse"]
  num_mse <- df_eval$value[df_eval$metric == "mse"]
  num_r2 <- df_eval$value[df_eval$metric == "r2"]
  num_mae <- df_eval$value[df_eval$metric == "mae"]

  # RMSE cannot be negative.
  testthat::expect_true(all(num_rmse >= 0))
  # MSE cannot be negative.
  testthat::expect_true(all(num_mse >= 0))
  # MAE cannot be negative.
  testthat::expect_true(all(num_mae >= 0))
  # R-squared may be negative, but cannot exceed one.
  testthat::expect_true(all(num_r2 <= 1))

  # Recalculate metrics using only the assessment sites for each fitted fold.
  df_fold <- df_pred[df_pred$site_id %in% list_cv_idx[[1]][[1]]$assessment, ]
  num_error <- df_fold$Sample_Measurement - df_fold$base_001
  # Model 1, fold 1 must contain 20 held-out sites times 24 hours.
  testthat::expect_equal(nrow(df_fold), 480L)
  # Model 1, fold 1 RMSE must agree with the saved held-out predictions.
  testthat::expect_equal(num_rmse[1], sqrt(mean(num_error^2)), tolerance = 1e-7)
  # Model 1, fold 1 MSE must agree with the saved held-out predictions.
  testthat::expect_equal(num_mse[1], mean(num_error^2), tolerance = 1e-7)
  # Model 1, fold 1 MAE must agree with the saved held-out predictions.
  testthat::expect_equal(num_mae[1], mean(abs(num_error)), tolerance = 1e-7)
  # Model 1, fold 1 R-squared must use its own held-out response variance.
  testthat::expect_equal(
    num_r2[1],
    1 -
      sum(num_error^2) /
        sum((df_fold$Sample_Measurement - mean(df_fold$Sample_Measurement))^2),
    tolerance = 1e-7
  )

  df_fold <- df_pred[df_pred$site_id %in% list_cv_idx[[1]][[2]]$assessment, ]
  num_error <- df_fold$Sample_Measurement - df_fold$base_001
  # Model 1, fold 2 must contain 20 held-out sites times 24 hours.
  testthat::expect_equal(nrow(df_fold), 480L)
  # Model 1, fold 2 RMSE must agree with the saved held-out predictions.
  testthat::expect_equal(num_rmse[2], sqrt(mean(num_error^2)), tolerance = 1e-7)
  # Model 1, fold 2 MSE must agree with the saved held-out predictions.
  testthat::expect_equal(num_mse[2], mean(num_error^2), tolerance = 1e-7)
  # Model 1, fold 2 MAE must agree with the saved held-out predictions.
  testthat::expect_equal(num_mae[2], mean(abs(num_error)), tolerance = 1e-7)
  # Model 1, fold 2 R-squared must use its own held-out response variance.
  testthat::expect_equal(
    num_r2[2],
    1 -
      sum(num_error^2) /
        sum((df_fold$Sample_Measurement - mean(df_fold$Sample_Measurement))^2),
    tolerance = 1e-7
  )

  df_fold <- df_pred[df_pred$site_id %in% list_cv_idx[[1]][[3]]$assessment, ]
  num_error <- df_fold$Sample_Measurement - df_fold$base_001
  # Model 1, fold 3 must contain 20 held-out sites times 24 hours.
  testthat::expect_equal(nrow(df_fold), 480L)
  # Model 1, fold 3 RMSE must agree with the saved held-out predictions.
  testthat::expect_equal(num_rmse[3], sqrt(mean(num_error^2)), tolerance = 1e-7)
  # Model 1, fold 3 MSE must agree with the saved held-out predictions.
  testthat::expect_equal(num_mse[3], mean(num_error^2), tolerance = 1e-7)
  # Model 1, fold 3 MAE must agree with the saved held-out predictions.
  testthat::expect_equal(num_mae[3], mean(abs(num_error)), tolerance = 1e-7)
  # Model 1, fold 3 R-squared must use its own held-out response variance.
  testthat::expect_equal(
    num_r2[3],
    1 -
      sum(num_error^2) /
        sum((df_fold$Sample_Measurement - mean(df_fold$Sample_Measurement))^2),
    tolerance = 1e-7
  )

  df_fold <- df_pred[df_pred$site_id %in% list_cv_idx[[1]][[4]]$assessment, ]
  num_error <- df_fold$Sample_Measurement - df_fold$base_001
  # Model 1, fold 4 must contain 20 held-out sites times 24 hours.
  testthat::expect_equal(nrow(df_fold), 480L)
  # Model 1, fold 4 RMSE must agree with the saved held-out predictions.
  testthat::expect_equal(num_rmse[4], sqrt(mean(num_error^2)), tolerance = 1e-7)
  # Model 1, fold 4 MSE must agree with the saved held-out predictions.
  testthat::expect_equal(num_mse[4], mean(num_error^2), tolerance = 1e-7)
  # Model 1, fold 4 MAE must agree with the saved held-out predictions.
  testthat::expect_equal(num_mae[4], mean(abs(num_error)), tolerance = 1e-7)
  # Model 1, fold 4 R-squared must use its own held-out response variance.
  testthat::expect_equal(
    num_r2[4],
    1 -
      sum(num_error^2) /
        sum((df_fold$Sample_Measurement - mean(df_fold$Sample_Measurement))^2),
    tolerance = 1e-7
  )

  df_fold <- df_pred[df_pred$site_id %in% list_cv_idx[[1]][[5]]$assessment, ]
  num_error <- df_fold$Sample_Measurement - df_fold$base_001
  # Model 1, fold 5 must contain 20 held-out sites times 24 hours.
  testthat::expect_equal(nrow(df_fold), 480L)
  # Model 1, fold 5 RMSE must agree with the saved held-out predictions.
  testthat::expect_equal(num_rmse[5], sqrt(mean(num_error^2)), tolerance = 1e-7)
  # Model 1, fold 5 MSE must agree with the saved held-out predictions.
  testthat::expect_equal(num_mse[5], mean(num_error^2), tolerance = 1e-7)
  # Model 1, fold 5 MAE must agree with the saved held-out predictions.
  testthat::expect_equal(num_mae[5], mean(abs(num_error)), tolerance = 1e-7)
  # Model 1, fold 5 R-squared must use its own held-out response variance.
  testthat::expect_equal(
    num_r2[5],
    1 -
      sum(num_error^2) /
        sum((df_fold$Sample_Measurement - mean(df_fold$Sample_Measurement))^2),
    tolerance = 1e-7
  )

  df_fold <- df_pred[df_pred$site_id %in% list_cv_idx[[2]][[1]]$assessment, ]
  num_error <- df_fold$Sample_Measurement - df_fold$base_002
  # Model 2, fold 1 must contain 20 held-out sites times 24 hours.
  testthat::expect_equal(nrow(df_fold), 480L)
  # Model 2, fold 1 RMSE must agree with the saved held-out predictions.
  testthat::expect_equal(num_rmse[6], sqrt(mean(num_error^2)), tolerance = 1e-7)
  # Model 2, fold 1 MSE must agree with the saved held-out predictions.
  testthat::expect_equal(num_mse[6], mean(num_error^2), tolerance = 1e-7)
  # Model 2, fold 1 MAE must agree with the saved held-out predictions.
  testthat::expect_equal(num_mae[6], mean(abs(num_error)), tolerance = 1e-7)
  # Model 2, fold 1 R-squared must use its own held-out response variance.
  testthat::expect_equal(
    num_r2[6],
    1 -
      sum(num_error^2) /
        sum((df_fold$Sample_Measurement - mean(df_fold$Sample_Measurement))^2),
    tolerance = 1e-7
  )

  df_fold <- df_pred[df_pred$site_id %in% list_cv_idx[[2]][[2]]$assessment, ]
  num_error <- df_fold$Sample_Measurement - df_fold$base_002
  # Model 2, fold 2 must contain 20 held-out sites times 24 hours.
  testthat::expect_equal(nrow(df_fold), 480L)
  # Model 2, fold 2 RMSE must agree with the saved held-out predictions.
  testthat::expect_equal(num_rmse[7], sqrt(mean(num_error^2)), tolerance = 1e-7)
  # Model 2, fold 2 MSE must agree with the saved held-out predictions.
  testthat::expect_equal(num_mse[7], mean(num_error^2), tolerance = 1e-7)
  # Model 2, fold 2 MAE must agree with the saved held-out predictions.
  testthat::expect_equal(num_mae[7], mean(abs(num_error)), tolerance = 1e-7)
  # Model 2, fold 2 R-squared must use its own held-out response variance.
  testthat::expect_equal(
    num_r2[7],
    1 -
      sum(num_error^2) /
        sum((df_fold$Sample_Measurement - mean(df_fold$Sample_Measurement))^2),
    tolerance = 1e-7
  )

  df_fold <- df_pred[df_pred$site_id %in% list_cv_idx[[2]][[3]]$assessment, ]
  num_error <- df_fold$Sample_Measurement - df_fold$base_002
  # Model 2, fold 3 must contain 20 held-out sites times 24 hours.
  testthat::expect_equal(nrow(df_fold), 480L)
  # Model 2, fold 3 RMSE must agree with the saved held-out predictions.
  testthat::expect_equal(num_rmse[8], sqrt(mean(num_error^2)), tolerance = 1e-7)
  # Model 2, fold 3 MSE must agree with the saved held-out predictions.
  testthat::expect_equal(num_mse[8], mean(num_error^2), tolerance = 1e-7)
  # Model 2, fold 3 MAE must agree with the saved held-out predictions.
  testthat::expect_equal(num_mae[8], mean(abs(num_error)), tolerance = 1e-7)
  # Model 2, fold 3 R-squared must use its own held-out response variance.
  testthat::expect_equal(
    num_r2[8],
    1 -
      sum(num_error^2) /
        sum((df_fold$Sample_Measurement - mean(df_fold$Sample_Measurement))^2),
    tolerance = 1e-7
  )

  df_fold <- df_pred[df_pred$site_id %in% list_cv_idx[[2]][[4]]$assessment, ]
  num_error <- df_fold$Sample_Measurement - df_fold$base_002
  # Model 2, fold 4 must contain 20 held-out sites times 24 hours.
  testthat::expect_equal(nrow(df_fold), 480L)
  # Model 2, fold 4 RMSE must agree with the saved held-out predictions.
  testthat::expect_equal(num_rmse[9], sqrt(mean(num_error^2)), tolerance = 1e-7)
  # Model 2, fold 4 MSE must agree with the saved held-out predictions.
  testthat::expect_equal(num_mse[9], mean(num_error^2), tolerance = 1e-7)
  # Model 2, fold 4 MAE must agree with the saved held-out predictions.
  testthat::expect_equal(num_mae[9], mean(abs(num_error)), tolerance = 1e-7)
  # Model 2, fold 4 R-squared must use its own held-out response variance.
  testthat::expect_equal(
    num_r2[9],
    1 -
      sum(num_error^2) /
        sum((df_fold$Sample_Measurement - mean(df_fold$Sample_Measurement))^2),
    tolerance = 1e-7
  )

  df_fold <- df_pred[df_pred$site_id %in% list_cv_idx[[2]][[5]]$assessment, ]
  num_error <- df_fold$Sample_Measurement - df_fold$base_002
  # Model 2, fold 5 must contain 20 held-out sites times 24 hours.
  testthat::expect_equal(nrow(df_fold), 480L)
  # Model 2, fold 5 RMSE must agree with the saved held-out predictions.
  testthat::expect_equal(
    num_rmse[10],
    sqrt(mean(num_error^2)),
    tolerance = 1e-7
  )
  # Model 2, fold 5 MSE must agree with the saved held-out predictions.
  testthat::expect_equal(num_mse[10], mean(num_error^2), tolerance = 1e-7)
  # Model 2, fold 5 MAE must agree with the saved held-out predictions.
  testthat::expect_equal(num_mae[10], mean(abs(num_error)), tolerance = 1e-7)
  # Model 2, fold 5 R-squared must use its own held-out response variance.
  testthat::expect_equal(
    num_r2[10],
    1 -
      sum(num_error^2) /
        sum((df_fold$Sample_Measurement - mean(df_fold$Sample_Measurement))^2),
    tolerance = 1e-7
  )

  # Return saved-model metadata as a list.
  testthat::expect_type(list_base_xgb_fit$model, "list")
  # Return the model index and the arguments needed for later prediction.
  testthat::expect_named(
    list_base_xgb_fit$model,
    c(
      "index", "xvar", "yvar", "stage", "passthrough",
      "fraction", "train_seed"
    )
  )
  # Retain all training rows unless sampling is requested.
  testthat::expect_identical(list_base_xgb_fit$model$fraction, 1)
  # Record the configured seed for reproducible sampling.
  testthat::expect_equal(
    list_base_xgb_fit$model$train_seed,
    beethoven::spark_environment()$int_seed
  )
  # Preserve the exact predictor order used by the feature assembler.
  testthat::expect_identical(list_base_xgb_fit$model$xvar, list_fit_args$xvar)
  # Preserve the response name for later prediction.
  testthat::expect_identical(list_base_xgb_fit$model$yvar, list_fit_args$yvar)
  # Preserve the model stage used to name prediction columns.
  testthat::expect_identical(list_base_xgb_fit$model$stage, list_fit_args$stage)

  df_model <- list_base_xgb_fit$model$index

  # Return the saved-model index as a data frame.
  testthat::expect_s3_class(df_model, "data.frame")
  # Include fold identifiers, saved paths, and actual training-row counts.
  testthat::expect_named(
    df_model,
    c("rset", "fold", "prediction", "path", "n_train")
  )
  # Each full analysis set contains 80 sites with 24 hours each.
  testthat::expect_equal(df_model$n_train, rep(1920, 10L))
  # Save one native booster for each of the ten fitted folds.
  testthat::expect_equal(nrow(df_model), 10L)
  # Do not omit model identifiers or saved paths.
  testthat::expect_false(anyNA(df_model))
  # Associate five saved fold models with each repeat.
  testthat::expect_identical(df_model$rset, rep(1:2, each = 5L))
  # Index all five folds in order within each repeat.
  testthat::expect_identical(df_model$fold, rep(1:5, 2L))
  # Map each fold model to the correct output prediction column.
  testthat::expect_identical(
    df_model$prediction,
    rep(c("base_001", "base_002"), each = 5L)
  )
  # Do not duplicate a repeat/fold model in the index.
  testthat::expect_identical(anyDuplicated(df_model[c("rset", "fold")]), 0L)
  # Return saved-model paths as a character vector.
  testthat::expect_type(df_model$path, "character")
  # Give every native booster a distinct file path.
  testthat::expect_identical(anyDuplicated(df_model$path), 0L)
  # Every indexed booster must exist after Spark disconnects.
  testthat::expect_true(all(file.exists(df_model$path)))
  # Every indexed booster must contain serialized model data.
  testthat::expect_true(all(file.info(df_model$path)$size > 0))
  # Return absolute model paths within the requested model directory.
  testthat::expect_identical(
    dirname(df_model$path),
    rep(normalizePath(chr_model, mustWork = TRUE), 10L)
  )
  # Name every UBJ file for its own repeat and fold.
  testthat::expect_identical(
    basename(df_model$path),
    c(
      "rset_001_fold_01.ubj",
      "rset_001_fold_02.ubj",
      "rset_001_fold_03.ubj",
      "rset_001_fold_04.ubj",
      "rset_001_fold_05.ubj",
      "rset_002_fold_01.ubj",
      "rset_002_fold_02.ubj",
      "rset_002_fold_03.ubj",
      "rset_002_fold_04.ubj",
      "rset_002_fold_05.ubj"
    )
  )
  # Index every saved UBJ file exactly once, with no unreported boosters.
  testthat::expect_setequal(
    df_model$path,
    list.files(
      chr_model,
      pattern = "\\.ubj$",
      recursive = TRUE,
      full.names = TRUE
    )
  )

  # ----------------------------------------------------------------------------
  # Omit params entirely to use defaults; keep one fold per repeat and two
  # rounds. Supply the cached local JAR explicitly to exercise XGBOOST_JARS.
  withr::local_envvar(c(
    XGB_NUM_ROUND = "2",
    XGBOOST_JARS = normalizePath(
      chr_test_xgboost_jars,
      mustWork = TRUE
    )
  ))
  list_default_xgb_fit <- beethoven::fit_xgb_spark(
    master = chr_master,
    home = chr_home,
    workspace = chr_workspace,
    database = "duckdb",
    input = db_input,
    pred = file.path(chr_test_dir, "pred-default"),
    model = file.path(chr_test_dir, "model-default"),
    rset = list(list_cv_idx[[1]][1], list_cv_idx[[2]][1]),
    xvar = list_fit_args$xvar,
    yvar = list_fit_args$yvar,
    dvar = list_fit_args$dvar,
    stage = list_fit_args$stage
  )

  # Repeat the default parameters for both learners, with one fitted fold each.
  testthat::expect_identical(list_default_xgb_fit$model$index$rset, c(1L, 2L))
  # Return four evaluation metrics for each of the two default-parameter fits.
  testthat::expect_equal(nrow(list_default_xgb_fit$eval), 8L)
  # Take the default boosting-round count from XGB_NUM_ROUND.
  testthat::expect_identical(list_default_xgb_fit$eval$num_round, rep(2L, 8L))
  # Apply the default tree depth to both learners.
  testthat::expect_identical(list_default_xgb_fit$eval$max_depth, rep(8L, 8L))
  # Apply the default learning rate to both learners.
  testthat::expect_equal(list_default_xgb_fit$eval$eta, rep(0.1, 8L))
  # Apply the default minimum child weight to both learners.
  testthat::expect_equal(list_default_xgb_fit$eval$min_child_weight, rep(1, 8L))
  # Apply the default row-sampling fraction to both learners.
  testthat::expect_equal(list_default_xgb_fit$eval$subsample, rep(0.8, 8L))
  # Apply the default column-sampling fraction to both learners.
  testthat::expect_equal(
    list_default_xgb_fit$eval$colsample_bytree,
    rep(0.8, 8L)
  )
  # Apply the default L2 regularization to both learners.
  testthat::expect_equal(list_default_xgb_fit$eval$lambda, rep(1, 8L))
  # Save native boosters when parameters are omitted.
  testthat::expect_true(all(file.exists(list_default_xgb_fit$model$index$path)))

  # Reuse these boosters to exercise XGBOOST_JARS in prediction too.
  db_default_pred <- beethoven::predict_xgb_spark(
    master = chr_master,
    home = chr_home,
    workspace = chr_workspace,
    input = testthat::test_path(
      "..",
      "testdata",
      "predict",
      "grid-ordered.parquet"
    ),
    models = list_default_xgb_fit$model,
    pred = file.path(chr_test_dir, "grid-pred-default")
  )
  # Produce prediction parts using the explicitly supplied local JAR.
  testthat::expect_gt(length(db_default_pred), 0L)
  # Leave prediction files readable after the local-JAR Spark session closes.
  testthat::expect_true(all(file.exists(db_default_pred)))
})

################################################################################
testthat::test_that("fit_xgb_spark failures", {
  # ----------------------------------------------------------------------------
  # Use valid fixtures as the baseline and change one input in each case.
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
    pattern = "spark-fit-failures-",
    tmpdir = normalizePath(testthat::test_path(".."), mustWork = TRUE)
  )
  chr_model <- file.path(chr_test_dir, "model")
  chr_pred <- file.path(chr_test_dir, "pred")
  chr_workspace <- file.path(chr_test_dir, "workspace")
  chr_master <- chr_test_master
  chr_home <- chr_test_home

  # ----------------------------------------------------------------------------
  # Invalid parameter tables and values must fail before Spark connects.
  # Reject a NULL parameter table.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = db_input,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = NULL
    ),
    regexp = "params.*data.frame"
  )

  # Reject a list in place of a parameter data frame.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = db_input,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = as.list(df_params)
    ),
    regexp = "params.*data.frame"
  )

  # Reject an empty parameter table.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = db_input,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = df_params[FALSE, , drop = FALSE]
    ),
    regexp = "params.*at least 1 rows"
  )

  # Require one parameter row for each CV repeat.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = db_input,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = df_params[1, , drop = FALSE]
    ),
    regexp = "params.*exactly 2 rows"
  )

  # Reject a parameter table missing lambda.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = db_input,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = df_params[, names(df_params) != "lambda", drop = FALSE]
    ),
    regexp = "missing elements.*lambda"
  )

  # Reject unsupported hyperparameter columns.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = db_input,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = transform(df_params, gamma = 0)
    ),
    regexp = "extra elements.*gamma"
  )

  df_bad_params <- df_params
  names(df_bad_params)[7] <- "eta"
  # Reject duplicate hyperparameter column names.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = db_input,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = df_bad_params
    ),
    regexp = "params.*unique colnames"
  )

  # Reject missing learning rates.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = db_input,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = transform(df_params, eta = NA_real_)
    ),
    regexp = "missing values.*eta"
  )

  # Reject NaN regularization values.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = db_input,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = transform(df_params, lambda = NaN)
    ),
    regexp = "missing values.*lambda"
  )

  # Reject infinite learning rates.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = db_input,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = transform(df_params, eta = Inf)
    ),
    regexp = "params\\$eta.*finite"
  )

  # Reject nonnumeric learning rates.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = db_input,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = transform(df_params, eta = "invalid")
    ),
    regexp = "params\\$eta.*numeric"
  )

  # Reject negative learning rates.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = db_input,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = transform(df_params, eta = -0.1)
    ),
    regexp = "params\\$eta"
  )

  # Reject learning rates greater than one.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = db_input,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = transform(df_params, eta = 1.1)
    ),
    regexp = "params\\$eta"
  )

  # Reject zero boosting rounds.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = db_input,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = transform(df_params, num_round = 0)
    ),
    regexp = "params\\$num_round"
  )

  # Reject fractional boosting rounds.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = db_input,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = transform(df_params, num_round = 1.5)
    ),
    regexp = "params\\$num_round.*integer"
  )

  # Reject boosting rounds outside the integer range.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = db_input,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = transform(df_params, num_round = .Machine$integer.max + 1)
    ),
    regexp = "params\\$num_round.*integer"
  )

  # Reject negative maximum tree depths.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = db_input,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = transform(df_params, max_depth = -1)
    ),
    regexp = "params\\$max_depth"
  )

  # Reject fractional maximum tree depths.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = db_input,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = transform(df_params, max_depth = 1.5)
    ),
    regexp = "params\\$max_depth.*integer"
  )

  # Reject negative minimum child weights.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = db_input,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = transform(df_params, min_child_weight = -1)
    ),
    regexp = "params\\$min_child_weight"
  )

  # Reject zero row-sampling fractions.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = db_input,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = transform(df_params, subsample = 0)
    ),
    regexp = "params\\$subsample"
  )

  # Reject negative row-sampling fractions.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = db_input,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = transform(df_params, subsample = -0.1)
    ),
    regexp = "params\\$subsample"
  )

  # Reject row-sampling fractions greater than one.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = db_input,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = transform(df_params, subsample = 1.1)
    ),
    regexp = "params\\$subsample"
  )

  # Reject zero column-sampling fractions.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = db_input,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = transform(df_params, colsample_bytree = 0)
    ),
    regexp = "params\\$colsample_bytree"
  )

  # Reject negative column-sampling fractions.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = db_input,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = transform(df_params, colsample_bytree = -0.1)
    ),
    regexp = "params\\$colsample_bytree"
  )

  # Reject column-sampling fractions greater than one.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = db_input,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = transform(df_params, colsample_bytree = 1.1)
    ),
    regexp = "params\\$colsample_bytree"
  )

  # Reject negative L2 regularization.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = db_input,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = transform(df_params, lambda = -1)
    ),
    regexp = "params\\$lambda"
  )

  # ----------------------------------------------------------------------------
  # Reuse bad fixtures; only missing paths and empty directories are local.
  chr_missing_input <- file.path(chr_test_dir, "missing.parquet")
  chr_empty_dir <- file.path(chr_test_dir, "empty")
  dir.create(chr_empty_dir)
  chr_truncated_input <- testthat::test_path(
    "..",
    "testdata",
    "fit",
    "failures",
    "truncated.parquet"
  )
  chr_rds_input <- testthat::test_path(
    "..",
    "testdata",
    "shared",
    "df_spark_sptmpl.rds"
  )
  chr_string_temp <- testthat::test_path(
    "..",
    "testdata",
    "fit",
    "failures",
    "string-temperature.parquet"
  )
  chr_missing_site <- testthat::test_path(
    "..",
    "testdata",
    "fit",
    "failures",
    "missing-site.parquet"
  )
  chr_missing_response <- testthat::test_path(
    "..",
    "testdata",
    "fit",
    "failures",
    "missing-response.parquet"
  )
  chr_empty_input <- testthat::test_path(
    "..",
    "testdata",
    "fit",
    "failures",
    "empty-data.parquet"
  )
  chr_missing_site_values <- testthat::test_path(
    "..",
    "testdata",
    "fit",
    "failures",
    "missing-site-values.parquet"
  )
  chr_infinite_response <- testthat::test_path(
    "..",
    "testdata",
    "fit",
    "failures",
    "infinite-response.parquet"
  )

  # ----------------------------------------------------------------------------
  # File, schema, response, and CV failures exercise the live Spark reader.
  # Reject a NULL input path instead of silently fitting without data.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = NULL,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = df_params
    ),
    regexp = "UNABLE_TO_INFER_SCHEMA"
  )

  # Reject a Parquet path that does not exist.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = chr_missing_input,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = df_params
    ),
    regexp = "PATH_NOT_FOUND"
  )

  # Reject an input directory containing no Parquet files.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = chr_empty_dir,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = df_params
    ),
    regexp = "UNABLE_TO_INFER_SCHEMA"
  )

  # Reject a truncated Parquet file with a missing footer.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = chr_truncated_input,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = df_params
    ),
    regexp = "CANNOT_READ_FILE_FOOTER"
  )

  # Reject an RDS file passed as Parquet input.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = chr_rds_input,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = df_params
    ),
    regexp = "CANNOT_READ_FILE_FOOTER"
  )

  # Reject incompatible predictor types across Parquet parts.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = c(db_input[1], chr_string_temp),
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = df_params
    ),
    regexp = "CANNOT_MERGE_SCHEMAS|CANNOT_MERGE_INCOMPATIBLE_DATA_TYPE"
  )

  # Reject data without the required site identifier column.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = chr_missing_site,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = df_params
    ),
    regexp = "UNRESOLVED_COLUMN"
  )

  # Reject data without the required response column.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = chr_missing_response,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = df_params
    ),
    regexp = "UNRESOLVED_COLUMN"
  )

  # Reject a character column declared as a numeric predictor.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = chr_string_temp,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = df_params
    ),
    regexp = "identical\\(chr_feat_merge_xvar, xvar\\)"
  )

  # Reject predictor names supplied in the wrong feature-vector order.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = db_input,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = rev(list_fit_args$xvar),
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = df_params
    ),
    regexp = "identical\\(chr_feat_merge_xvar, xvar\\)"
  )

  # Reject an empty dataset even when its Parquet schema is valid.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = chr_empty_input,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = df_params
    ),
    regexp = "int_allsites > 0L"
  )

  # Reject data in which every site identifier is missing.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = chr_missing_site_values,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = df_params
    ),
    regexp = "int_allsites > 0L"
  )

  # Preserve the original training error instead of retrying invalid labels.
  withr::local_options(list(spark.stage.maxConsecutiveAttempts = 1L))
  # Reject infinite responses that make XGBoost's initial base score nonfinite.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = chr_infinite_response,
      pred = chr_pred,
      model = chr_model,
      rset = list_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = df_params
    ),
    regexp = "base_score(.|\n)*std::isinf"
  )

  list_bad_cv_idx <- list_cv_idx
  list_bad_cv_idx[[1]][[1]]$assessment <- c(
    list_cv_idx[[1]][[1]]$assessment,
    list_cv_idx[[1]][[1]]$analysis[1]
  )
  # Reject overlapping analysis and assessment sites within a CV fold.
  testthat::expect_error(
    beethoven::fit_xgb_spark(
      master = chr_master,
      home = chr_home,
      workspace = chr_workspace,
      database = "duckdb",
      input = db_input,
      pred = chr_pred,
      model = chr_model,
      rset = list_bad_cv_idx,
      xvar = list_fit_args$xvar,
      yvar = list_fit_args$yvar,
      dvar = list_fit_args$dvar,
      stage = list_fit_args$stage,
      params = df_params
    ),
    regexp = "length\\(chr_overlap\\) == 0L"
  )
})

################################################################################
