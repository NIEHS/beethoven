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
df_train_site_counts <- beethoven::count_sites(
  db_train_pred_base_oof_sptmpl
)
beethoven::assert_cv_folds(
  folds = list_outer_cv_idx,
  sites = df_train_site_counts$site_id,
  v = length(list_outer_cv_idx)
)
num_meta_obs <- sum(df_train_site_counts$n_obs)

################################################################################
# Compare depth, learning rate, and regularization for ten meta candidates.
df_meta_params_grid <- data.frame(
  max_depth = c(1L, 2L, 3L, 2L, 2L, 1L, 1L, 1L, 2L, 3L),
  min_child_weight = c(10, 10, 10, 10, 100, 10, 10, 100, 100, 100),
  eta = c(0.1, 0.1, 0.1, 0.05, 0.1, 0.05, 0.1, 0.05, 0.05, 0.05),
  num_round = c(
    200L,
    200L,
    200L,
    400L,
    200L,
    400L,
    400L,
    400L,
    400L,
    400L
  ),
  subsample = 0.8,
  colsample_bytree = 1,
  lambda = c(10, 10, 10, 10, 30, 10, 10, 30, 30, 30)
)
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
# Pool observation errors and select the first minimum across all folds.
list_meta_selection <- beethoven::select_best(
  input = list_meta_cv_fit$pred,
  params = df_meta_params_grid,
  yvar = list_base_params_static$yvar,
  n_obs = num_meta_obs
)
df_meta_eval <- list_meta_selection$eval
df_meta_params_best <- list_meta_selection$params
message(
  "Selected meta candidate ",
  df_meta_eval$candidate[df_meta_eval$selected],
  " with pooled outer MAE ",
  signif(df_meta_eval$mae[df_meta_eval$selected], 6L)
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
