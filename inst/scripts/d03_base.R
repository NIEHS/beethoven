################################################################################
# Nested base-learner tuning and outer out-of-fold predictions.

################################################################################
# Load libraries and source local functions.
library(beethoven)

################################################################################
# Import configured variables and inputs.
int_base_iter <- snakemake@params[["int_base_iter"]]
db_train_feat_split_sptmpl <- qs2::qs_read(snakemake@input[[
  "db_train_feat_split_sptmpl"
]])
list_base_params_static <- qs2::qs_read(snakemake@input[[
  "list_base_params_static"
]])
list_outer_cv_idx <- qs2::qs_read(snakemake@input[["list_outer_cv_idx"]])
list_inner_cv_idx <- qs2::qs_read(snakemake@input[["list_inner_cv_idx"]])

################################################################################
# Ensure selection is based on MAE.
checkmate::assert_choice(list_base_params_static$metric, "mae")

################################################################################
# Set learner and candidate counts.
int_base_iter <- 3L
int_base_candidates <- 8L

################################################################################
# Define eight ordered candidates for each base learner.
df_base_params_grid <- rbind(
  # base_001: deeper trees, including the current winning configuration.
  data.frame(
    max_depth = c(8L, 7L, 8L, 8L, 8L, 8L, 8L, 7L),
    min_child_weight = c(10, 10, 10, 10, 30, 10, 100, 10),
    eta = c(0.05, 0.05, 0.075, 0.10, 0.05, 0.05, 0.05, 0.075),
    num_round = c(400L, 400L, 300L, 200L, 400L, 600L, 400L, 300L)
  ),
  # base_002: shallow trees with additional boosting rounds.
  data.frame(
    max_depth = c(2L, 2L, 3L, 3L, 3L, 4L, 2L, 3L),
    min_child_weight = c(10, 10, 10, 10, 10, 10, 10, 30),
    eta = c(0.10, 0.10, 0.10, 0.10, 0.05, 0.10, 0.05, 0.10),
    num_round = c(400L, 600L, 400L, 600L, 600L, 400L, 600L, 600L)
  ),
  # base_003: intermediate depth and computational cost.
  data.frame(
    max_depth = c(5L, 6L, 6L, 6L, 6L, 5L, 5L, 6L),
    min_child_weight = c(10, 10, 10, 10, 30, 10, 30, 10),
    eta = c(0.10, 0.10, 0.075, 0.05, 0.075, 0.05, 0.075, 0.05),
    num_round = c(300L, 300L, 400L, 400L, 400L, 400L, 400L, 600L)
  )
)
df_base_params_grid$subsample <- 0.7
df_base_params_grid$colsample_bytree <- 0.7
df_base_params_grid$lambda <- 30
checkmate::assert_true(
  int_base_iter * int_base_candidates <= nrow(df_base_params_grid)
)

################################################################################
# Assign eight consecutive rows per learner and reuse them across all folds.
list_base_params_grid <- stats::setNames(
  lapply(
    seq_len(int_base_iter),
    function(x) {
      int_rows <- seq_len(int_base_candidates) + (x - 1L) * int_base_candidates
      df_base_params_grid[int_rows, , drop = FALSE]
    }
  ),
  sprintf("base_%03d", seq_len(int_base_iter))
)

################################################################################
# Define covariates to retain beside the base predictions.
chr_base_passthrough <- c(
  # Diurnal and seasonal timing.
  "tm_diurnal_sin_1",
  "tm_diurnal_cos_1",
  "tm_annual_sin_1",
  "tm_annual_cos_1",

  # Smoke.
  "light_00000",
  "medium_00000",
  "heavy_00000",

  # Atmospheric composition.
  "pm25_rh35_gcc_0",
  "co_0",

  # Mixing, transport, humidity, temperature, and precipitation.
  "hpbl_sfc_0",
  "ugrd_10magl_0",
  "vgrd_10magl_0",
  "rh_2magl_0",
  "tmp_2magl_0",
  "fricv_sfc_0",
  "apcp_sfc_0"
)

################################################################################
# Set Spark cluster environmental variables.
Sys.setenv(
  SPARK_CORES_MAX = "64",
  SPARK_EXECUTOR_CORES = "2",
  SPARK_EXECUTOR_MEMORY = "4g",
  SPARK_SHUFFLE_PARTITIONS = "128",
  XGB_NUM_WORKERS = "32",
  XGB_NTHREAD = "2",
  XGB_SEED = "20260904",
  XGB_MAX_ROWS = "0"
)

################################################################################
# Import Spark connection details.
chr_spark_master <- readLines("input/.hidden/chr_spark_local.txt")
chr_spark_home <- readLines("input/.hidden/chr_spark_home.txt")

################################################################################
# Count observations per site without collecting the full predictor table.
# Counts verify that inner tuning covers all requested hours.
df_train_site_counts <- beethoven::count_sites(
  db_train_feat_split_sptmpl
)

################################################################################
# Derive model and prediction directories from their declared output files.
chr_model_directory <- dirname(snakemake@output[["list_base_xgb_fit"]])
chr_pred_directory <- dirname(snakemake@output[[
  "db_train_pred_base_oof_sptmpl"
]])
dir.create(chr_model_directory, recursive = TRUE, showWarnings = FALSE)
dir.create(chr_pred_directory, recursive = TRUE, showWarnings = FALSE)

################################################################################
# For each outer fold, tune every learner before predicting its held-out sites.
list_base_xgb_fit <- stats::setNames(
  lapply(
    names(list_outer_cv_idx),
    function(x) {
      message("Outer fold: ", x)
      list_outer_fold <- list_outer_cv_idx[[x]]
      list_inner_folds <- list_inner_cv_idx[[x]]
      chr_outer_model_directory <- file.path(chr_model_directory, x)
      chr_outer_pred_directory <- file.path(chr_pred_directory, x)
      num_inner_obs <- sum(df_train_site_counts$n_obs[
        df_train_site_counts$site_id %in% list_outer_fold$analysis
      ])
      # Inner tuning uses only the current outer analysis sites.
      list_base_inner_fit <- stats::setNames(
        lapply(
          names(list_base_params_grid),
          function(y) {
            df_candidates <- list_base_params_grid[[y]]
            # Repeat the same inner partition for each candidate configuration.
            list_inner_rset <- rep(list(list_inner_folds), nrow(df_candidates))
            list_inner_fit <- beethoven::fit_xgb_spark(
              master = chr_spark_master,
              home = chr_spark_home,
              workspace = file.path(getwd(), "spark-warehouse"),
              database = "duckdb",
              input = db_train_feat_split_sptmpl,
              pred = file.path(chr_outer_pred_directory, "inner", y),
              model = file.path(chr_outer_model_directory, "inner", y),
              rset = list_inner_rset,
              xvar = list_base_params_static$xvar,
              yvar = list_base_params_static$yvar,
              dvar = list_base_params_static$dvar,
              stage = "candidate",
              params = df_candidates,
              fraction = 0.25
            )
            # Pool errors across observations so unequal folds get fair weight.
            list_inner_selection <- beethoven::select_best(
              input = list_inner_fit$pred,
              params = df_candidates,
              yvar = list_base_params_static$yvar,
              n_obs = num_inner_obs
            )
            df_inner_eval <- data.frame(
              outer_fold = x,
              learner = y,
              list_inner_selection$eval
            )
            list(
              fit = list_inner_fit,
              eval = df_inner_eval,
              params = list_inner_selection$params
            )
          }
        ),
        names(list_base_params_grid)
      )
      ##########################################################################
      # Refit on all outer analysis sites, including inner buffer exclusions.
      df_base_params_best <- do.call(
        rbind,
        lapply(list_base_inner_fit, "[[", "params")
      )
      list_outer_rset <- rep(
        list(stats::setNames(list(list_outer_fold), x)),
        length(list_base_params_grid)
      )
      list_outer_fit <- beethoven::fit_xgb_spark(
        master = chr_spark_master,
        home = chr_spark_home,
        workspace = file.path(getwd(), "spark-warehouse"),
        database = "duckdb",
        input = db_train_feat_split_sptmpl,
        pred = file.path(chr_outer_pred_directory, "outer"),
        model = file.path(chr_outer_model_directory, "outer"),
        rset = list_outer_rset,
        xvar = list_base_params_static$xvar,
        yvar = list_base_params_static$yvar,
        dvar = list_base_params_static$dvar,
        stage = "base",
        params = df_base_params_best,
        passthrough = chr_base_passthrough
      )
      # Retain candidate evaluations, selected parameters, and outer refits.
      list_base_xgb_outer_fit <- list(
        inner = list_base_inner_fit,
        params = df_base_params_best,
        fit = list_outer_fit
      )
      qs2::qs_save(
        list_base_xgb_outer_fit,
        file.path(chr_outer_model_directory, "list_base_xgb_outer_fit.qs")
      )
      list_base_xgb_outer_fit
    }
  ),
  names(list_outer_cv_idx)
)

################################################################################
# Collect outer OOF prediction paths, keyed by site_id and time.
db_train_pred_base_oof_sptmpl <- unlist(
  lapply(list_base_xgb_fit, function(x) x$fit$pred),
  use.names = FALSE
)

################################################################################
# Save the outer OOF manifest and nested fitting results.
qs2::qs_save(
  db_train_pred_base_oof_sptmpl,
  snakemake@output[["db_train_pred_base_oof_sptmpl"]]
)
qs2::qs_save(
  list_base_xgb_fit,
  snakemake@output[["list_base_xgb_fit"]]
)
