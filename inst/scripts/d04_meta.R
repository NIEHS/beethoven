################################################################################
# Development script for spark-dispatched XGBoost meta learner models.
# Mitchell Manware
# 20 October 2026

################################################################################
# Load libraries and source local functions.
library(DBI)
library(dplyr)
library(sparklyr)
source("R/spark.R")

################################################################################
# Import configured variables and inputs.
list_base_params_static <- qs2::qs_read(snakemake@input[[
  "list_base_params_static"
]])
db_train_pred_base_oof_sptmpl <- qs2::qs_read(snakemake@input[[
  "db_train_pred_base_oof_sptmpl"
]])
list_meta_cv_idx <- qs2::qs_read(snakemake@input[["list_meta_cv_idx"]])

################################################################################
# Import Spark connection details.
chr_spark_master <- readLines("input/.hidden/chr_spark_local.txt")
chr_spark_home <- readLines("input/.hidden/chr_spark_home.txt")

################################################################################
# Set Spark cluster environmental variables.
Sys.setenv(
  SPARK_CORES_MAX = "64",
  SPARK_EXECUTOR_CORES = "2",
  SPARK_EXECUTOR_MEMORY = "4g",
  SPARK_SHUFFLE_PARTITIONS = "128",
  XGB_NUM_WORKERS = "32",
  XGB_NTHREAD = "2",
  XGB_NUM_ROUND = "100"
)
################################################################################
# Extract base learner column names from parquet file.
chr_train_pred_base_names <- grep(
  "base_",
  arrow::open_dataset(
    db_train_pred_base_oof_sptmpl,
    format = "parquet",
    unify_schemas = TRUE
  )$schema$names,
  value = TRUE
)

################################################################################
# Define and sample hyperparameter search grid.
df_meta_params_grid <- expand.grid(
  max_depth = c(1L, 2L, 3L),
  min_child_weight = c(10, 50, 200),
  eta = c(0.03, 0.05, 0.1),
  num_round = c(100L, 300L, 600L),
  subsample = c(0.8, 1),
  colsample_bytree = 1,
  lambda = c(1, 10, 100)
)
df_meta_params_grid <- df_meta_params_grid |>
  dplyr::filter(
    (eta == 0.03 & num_round %in% c(300L, 600L)) |
      (eta == 0.05 & num_round %in% c(100L, 300L, 600L)) |
      (eta == 0.1 & num_round %in% c(100L, 300L))
  )
df_meta_params_grid <- df_meta_params_grid[
  sample(nrow(df_meta_params_grid), length(list_meta_cv_idx)),
]

################################################################################
# Fit XGBoost models in Spark; collect full predictions and performance metrics.
list_meta_xgb_fit <- fit_xgb_spark(
  master = chr_spark_master,
  home = chr_spark_home,
  workspace = file.path(getwd(), "spark-warehouse"),
  database = "duckdb",
  input = db_train_pred_base_oof_sptmpl,
  pred = "output/train/pred/meta/oof/data/",
  model = "output/model/meta/",
  rset = rep(list_meta_cv_idx[1], nrow(df_meta_params_grid)),
  xvar = c("lon", "lat", chr_train_pred_base_names),
  yvar = list_base_params_static$yvar,
  dvar = list_base_params_static$dvar,
  stage = "meta",
  params = df_meta_params_grid
)

################################################################################
qs2::qs_save(
  list_meta_xgb_fit$pred,
  snakemake@output[["db_train_pred_meta_oof_sptmpl"]]
)
qs2::qs_save(list_meta_xgb_fit$eval, snakemake@output[["dt_meta_xgb_eval"]])
qs2::qs_save(
  list_meta_xgb_fit$model,
  snakemake@output[["list_meta_xgb_model"]]
)
