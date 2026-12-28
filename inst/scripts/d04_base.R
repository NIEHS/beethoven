################################################################################
# Nested base-learner tuning and outer out-of-fold predictions.

################################################################################
# Load libraries and source local functions.
library(beethoven)

################################################################################
# Import configured variables and inputs.
db_train_feat_split_sptmpl <- qs2::qs_read(snakemake@input[[
  "db_train_feat_split_sptmpl"
]])
list_base_params_static <- qs2::qs_read(snakemake@input[[
  "list_base_params_static"
]])
list_outer_cv_idx <- qs2::qs_read(snakemake@input[["list_outer_cv_idx"]])
list_inner_cv_idx <- qs2::qs_read(snakemake@input[["list_inner_cv_idx"]])
list_base_params_grid <- qs2::qs_read(snakemake@input[[
  "list_base_params_grid"
]])

################################################################################
# Ensure selection is based on MAE.
checkmate::assert_choice(list_base_params_static$metric, "mae")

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
chr_spark_master <- readLines(snakemake@params[["chr_spark_master"]])
chr_spark_home <- readLines(snakemake@params[["chr_spark_home"]])

################################################################################
# Count observations per site without collecting the full predictor table.
# Counts verify that inner tuning covers all requested hours.
chr_site_counts_sql <- paste(
  "SELECT site_id, COUNT(*) AS n_obs",
  "FROM parquet_data GROUP BY site_id"
)
db_train_connection <- beethoven::parquet_connect(db_train_feat_split_sptmpl)
df_train_site_counts <- tryCatch(
  DBI::dbGetQuery(db_train_connection, chr_site_counts_sql),
  finally = beethoven::parquet_close(db_train_connection)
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
            int_candidate <- seq_len(nrow(df_candidates))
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
              params = df_candidates
            )
            # Pool errors across observations so unequal folds get fair weight.
            db_inner_connection <- beethoven::parquet_connect(
              list_inner_fit$pred
            )
            df_inner_summary <- tryCatch(
              {
                chr_response_sql <- as.character(DBI::dbQuoteIdentifier(
                  db_inner_connection,
                  list_base_params_static$yvar
                ))
                chr_prediction_sql <- as.character(DBI::dbQuoteIdentifier(
                  db_inner_connection,
                  sprintf("candidate_%03d", int_candidate)
                ))
                chr_error_sql <- paste(
                  chr_prediction_sql,
                  "-",
                  chr_response_sql
                )
                chr_loss_sql <- sprintf(
                  "COUNT(%s) AS n_%d, AVG(ABS(%s)) AS mae_%d",
                  chr_error_sql,
                  int_candidate,
                  chr_error_sql,
                  int_candidate
                )
                DBI::dbGetQuery(
                  db_inner_connection,
                  paste0(
                    "SELECT COUNT(*) AS n_total, ",
                    paste(chr_loss_sql, collapse = ", "),
                    " FROM parquet_data"
                  )
                )
              },
              finally = beethoven::parquet_close(db_inner_connection)
            )
            df_inner_eval <- data.frame(
              outer_fold = x,
              learner = y,
              candidate = int_candidate,
              n_obs = as.numeric(unlist(
                df_inner_summary[paste0("n_", int_candidate)],
                use.names = FALSE
              )),
              mae = as.numeric(unlist(
                df_inner_summary[paste0("mae_", int_candidate)],
                use.names = FALSE
              )),
              df_candidates
            )
            checkmate::assert_true(df_inner_summary$n_total == num_inner_obs)
            checkmate::assert_true(all(df_inner_eval$n_obs == num_inner_obs))
            checkmate::assert_numeric(
              df_inner_eval$mae,
              lower = 0,
              finite = TRUE,
              any.missing = FALSE
            )
            # Break MAE ties by choosing the first candidate in grid order.
            int_best_candidate <- which.min(df_inner_eval$mae)
            df_inner_eval$selected <-
              df_inner_eval$candidate == int_best_candidate
            list(
              fit = list_inner_fit,
              eval = df_inner_eval,
              params = df_candidates[int_best_candidate, , drop = FALSE]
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
