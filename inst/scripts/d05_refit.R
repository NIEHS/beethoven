################################################################################
# Refit selected base and meta learners on all retained training sites.

################################################################################
# Load libraries.
library(beethoven)

################################################################################
# Import training and validation inputs and the completed tuning results.
db_train_feat_split_sptmpl <- qs2::qs_read(snakemake@input[[
  "db_train_feat_split_sptmpl"
]])
db_test_feat_split_sptmpl <- qs2::qs_read(snakemake@input[[
  "db_test_feat_split_sptmpl"
]])
db_train_pred_base_oof_sptmpl <- qs2::qs_read(snakemake@input[[
  "db_train_pred_base_oof_sptmpl"
]])
sf_train_sites_split_sp <- qs2::qs_read(snakemake@input[[
  "sf_train_sites_split_sp"
]])
sf_test_sites_split_sp <- qs2::qs_read(snakemake@input[[
  "sf_test_sites_split_sp"
]])
list_base_params_static <- qs2::qs_read(snakemake@input[[
  "list_base_params_static"
]])
list_base_xgb_fit <- qs2::qs_read(snakemake@input[["list_base_xgb_fit"]])
list_meta_xgb_fit <- qs2::qs_read(snakemake@input[["list_meta_xgb_fit"]])

################################################################################
# Pool each candidate's inner-CV MAE across the outer iterations.
chr_base_learners <- names(list_base_xgb_fit[[1L]]$inner)
chr_base_parameters <- names(list_base_xgb_fit[[1L]]$params)
dt_base_inner_eval <- data.table::rbindlist(
  lapply(
    list_base_xgb_fit,
    function(x) {
      data.table::rbindlist(lapply(x$inner, "[[", "eval"))
    }
  )
)
dt_base_refit_eval <- dt_base_inner_eval[,
  list(mae = stats::weighted.mean(mae, n_obs)),
  by = c("learner", "candidate", chr_base_parameters)
]

################################################################################
# Lowest MAE, then fewer rounds, shallower trees, and lowest candidate ID.
# Secondary criteria apply only to exact MAE ties.
data.table::setorderv(
  dt_base_refit_eval,
  c("learner", "mae", "num_round", "max_depth", "candidate")
)

################################################################################
# Take the first ranked candidate per learner, in the model-template order.
df_base_params_best <- as.data.frame(dt_base_refit_eval[
  match(chr_base_learners, dt_base_refit_eval$learner),
  chr_base_parameters,
  with = FALSE
])
df_meta_params_best <- list_meta_xgb_fit$params
list_base_model_template <- list_base_xgb_fit[[1L]]$fit$model
list_meta_model_template <- list_meta_xgb_fit$fit$model

################################################################################
# Use all training sites for analysis and validation sites for assessment only.
chr_train_sites_sp <- sf_train_sites_split_sp$site_id
chr_test_sites_sp <- sf_test_sites_split_sp$site_id
checkmate::assert_disjunct(chr_train_sites_sp, chr_test_sites_sp)
list_refit_idx <- list(
  Refit = list(analysis = chr_train_sites_sp, assessment = chr_test_sites_sp)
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
# Refit each base learner once and predict the reserved validation sites.
# Assessment outcomes are evaluated by the fitter but never select parameters.
list_base_xgb_refit <- beethoven::fit_xgb_spark(
  master = chr_spark_master,
  home = chr_spark_home,
  workspace = file.path(getwd(), "spark-warehouse"),
  database = "duckdb",
  input = c(db_train_feat_split_sptmpl, db_test_feat_split_sptmpl),
  pred = file.path(
    dirname(snakemake@output[["db_test_pred_base_mean_sptmpl"]]),
    "refit"
  ),
  model = dirname(snakemake@output[["list_base_xgb_model"]]),
  rset = rep(list(list_refit_idx), nrow(df_base_params_best)),
  xvar = list_base_model_template$xvar,
  yvar = list_base_params_static$yvar,
  dvar = list_base_params_static$dvar,
  stage = "base",
  params = df_base_params_best,
  passthrough = list_base_model_template$passthrough
)

################################################################################
# Fit the meta learner on training OOF rows and assess on new base predictions.
# Keep training OOF predictions fixed for the final meta fit.
list_meta_xgb_refit <- beethoven::fit_xgb_spark(
  master = chr_spark_master,
  home = chr_spark_home,
  workspace = file.path(getwd(), "spark-warehouse"),
  database = "duckdb",
  input = c(db_train_pred_base_oof_sptmpl, list_base_xgb_refit$pred),
  pred = file.path(
    dirname(snakemake@output[["db_test_pred_meta_mean_sptmpl"]]),
    "refit"
  ),
  model = dirname(snakemake@output[["list_meta_xgb_model"]]),
  rset = rep(list(list_refit_idx), nrow(df_meta_params_best)),
  xvar = list_meta_model_template$xvar,
  yvar = list_base_params_static$yvar,
  dvar = list_base_params_static$dvar,
  stage = "meta",
  params = df_meta_params_best
)

################################################################################
# Retain selected parameters with the final model metadata for prediction.
list_base_xgb_model <- list_base_xgb_refit$model
list_base_xgb_model$params <- df_base_params_best
list_meta_xgb_model <- list_meta_xgb_refit$model
list_meta_xgb_model$params <- df_meta_params_best
db_test_pred_base_mean_sptmpl <- list_base_xgb_refit$pred
db_test_pred_meta_mean_sptmpl <- list_meta_xgb_refit$pred

################################################################################
# Publish the final models and validation predictions after both fits succeed.
qs2::qs_save(list_base_xgb_model, snakemake@output[["list_base_xgb_model"]])
qs2::qs_save(list_meta_xgb_model, snakemake@output[["list_meta_xgb_model"]])
qs2::qs_save(
  db_test_pred_base_mean_sptmpl,
  snakemake@output[["db_test_pred_base_mean_sptmpl"]]
)
qs2::qs_save(
  db_test_pred_meta_mean_sptmpl,
  snakemake@output[["db_test_pred_meta_mean_sptmpl"]]
)
