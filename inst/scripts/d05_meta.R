################################################################################
# Tune one meta learner on the existing outer folds of the base OOF data.

################################################################################
# Load libraries.
library(beethoven)

################################################################################
# Import configured variables and inputs.
list_base_params_static <- qs2::qs_read(snakemake@input[[
  "list_base_params_static"
]])
db_train_pred_base_oof_sptmpl <- qs2::qs_read(snakemake@input[[
  "db_train_pred_base_oof_sptmpl"
]])
list_outer_cv_idx <- qs2::qs_read(snakemake@input[["list_outer_cv_idx"]])

################################################################################
# Ensure selection is based on MAE.
checkmate::assert_choice(list_base_params_static$metric, "mae")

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
# Extract meta predictors, including any retained base covariates.
chr_meta_xvar <- setdiff(
  arrow::open_dataset(
    db_train_pred_base_oof_sptmpl,
    format = "parquet",
    unify_schemas = TRUE
  )$schema$names,
  c(list_base_params_static$dvar, list_base_params_static$yvar)
)

################################################################################
# Count observations and check that the existing outer folds cover the input.
db_train_connection <- beethoven::parquet_connect(
  db_train_pred_base_oof_sptmpl
)
df_train_site_counts <- tryCatch(
  DBI::dbGetQuery(
    db_train_connection,
    "SELECT site_id, COUNT(*) AS n_obs FROM parquet_data GROUP BY site_id"
  ),
  finally = beethoven::parquet_close(db_train_connection)
)
beethoven::assert_cv_folds(
  folds = list_outer_cv_idx,
  sites = df_train_site_counts$site_id,
  v = length(list_outer_cv_idx)
)
num_meta_obs <- sum(df_train_site_counts$n_obs)

################################################################################
# Keep four candidate configurations inexpensive for the construction test.
df_meta_params_grid <- expand.grid(
  max_depth = c(2L, 3L),
  min_child_weight = 1,
  eta = c(0.1, 0.2),
  num_round = 10L,
  subsample = 0.3,
  colsample_bytree = 1,
  lambda = 1,
  KEEP.OUT.ATTRS = FALSE
)
int_candidate <- seq_len(nrow(df_meta_params_grid))
list_meta_rset <- rep(list(list_outer_cv_idx), nrow(df_meta_params_grid))

################################################################################
# Derive model and prediction directories from their declared output files.
chr_model_directory <- dirname(snakemake@output[["list_meta_xgb_fit"]])
chr_pred_directory <- dirname(snakemake@output[[
  "db_train_pred_meta_oof_sptmpl"
]])
dir.create(chr_model_directory, recursive = TRUE, showWarnings = FALSE)
dir.create(chr_pred_directory, recursive = TRUE, showWarnings = FALSE)

################################################################################
# Evaluate every candidate on the same outer folds, using fixed base OOF data.
list_meta_cv_fit <- beethoven::fit_xgb_spark(
  master = chr_spark_master,
  home = chr_spark_home,
  workspace = file.path(getwd(), "spark-warehouse"),
  database = "duckdb",
  input = db_train_pred_base_oof_sptmpl,
  pred = file.path(chr_pred_directory, "cv"),
  model = file.path(chr_model_directory, "cv"),
  rset = list_meta_rset,
  xvar = chr_meta_xvar,
  yvar = list_base_params_static$yvar,
  dvar = list_base_params_static$dvar,
  stage = "candidate",
  params = df_meta_params_grid
)

################################################################################
# Pool errors across observations so unequal folds get fair weight.
db_meta_connection <- beethoven::parquet_connect(list_meta_cv_fit$pred)
df_meta_summary <- tryCatch(
  {
    chr_response_sql <- as.character(DBI::dbQuoteIdentifier(
      db_meta_connection,
      list_base_params_static$yvar
    ))
    chr_prediction_sql <- as.character(DBI::dbQuoteIdentifier(
      db_meta_connection,
      sprintf("candidate_%03d", int_candidate)
    ))
    chr_error_sql <- paste(chr_prediction_sql, "-", chr_response_sql)
    chr_loss_sql <- sprintf(
      "COUNT(%s) AS n_%d, AVG(ABS(%s)) AS mae_%d",
      chr_error_sql,
      int_candidate,
      chr_error_sql,
      int_candidate
    )
    DBI::dbGetQuery(
      db_meta_connection,
      paste0(
        "SELECT COUNT(*) AS n_total, ",
        paste(chr_loss_sql, collapse = ", "),
        " FROM parquet_data"
      )
    )
  },
  finally = beethoven::parquet_close(db_meta_connection)
)
df_meta_eval <- data.frame(
  candidate = int_candidate,
  n_obs = as.numeric(unlist(
    df_meta_summary[paste0("n_", int_candidate)],
    use.names = FALSE
  )),
  mae = as.numeric(unlist(
    df_meta_summary[paste0("mae_", int_candidate)],
    use.names = FALSE
  )),
  df_meta_params_grid
)
checkmate::assert_true(df_meta_summary$n_total == num_meta_obs)
checkmate::assert_true(all(df_meta_eval$n_obs == num_meta_obs))
checkmate::assert_numeric(
  df_meta_eval$mae,
  lower = 0,
  finite = TRUE,
  any.missing = FALSE
)

################################################################################
# Select one configuration across all folds; break ties by candidate order.
int_best_candidate <- which.min(df_meta_eval$mae)
df_meta_eval$selected <- df_meta_eval$candidate == int_best_candidate
df_meta_params_best <- df_meta_params_grid[int_best_candidate, , drop = FALSE]
message(
  "Selected meta candidate ",
  int_best_candidate,
  " with pooled outer MAE ",
  signif(df_meta_eval$mae[int_best_candidate], 6L)
)
list_meta_xgb_fit <- list(
  fit = list_meta_cv_fit,
  eval = df_meta_eval,
  params = df_meta_params_best
)
db_train_pred_meta_oof_sptmpl <- list_meta_cv_fit$pred
dt_meta_xgb_eval <- data.table::as.data.table(df_meta_eval)

################################################################################
# Save candidate OOF predictions and tuning results; full-data fitting is later.
dir.create(
  dirname(snakemake@output[["dt_meta_xgb_eval"]]),
  recursive = TRUE,
  showWarnings = FALSE
)
qs2::qs_save(
  db_train_pred_meta_oof_sptmpl,
  snakemake@output[["db_train_pred_meta_oof_sptmpl"]]
)
qs2::qs_save(dt_meta_xgb_eval, snakemake@output[["dt_meta_xgb_eval"]])
qs2::qs_save(list_meta_xgb_fit, snakemake@output[["list_meta_xgb_fit"]])
