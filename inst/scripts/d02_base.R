################################################################################
# Development script for spark-dispatched XGBoost base learner models.
# Mitchell Manware
# 27 October 2026

################################################################################
# Load libraries and source local functions.
library(DBI)
library(dplyr)
library(sparklyr)
source("R/spark.R")

################################################################################
# Import configured variables and inputs.
db_train_feat_sptmpl <- qs2::qs_read(snakemake@input[["db_train_feat_sptmpl"]])
list_base_params_static <- qs2::qs_read(snakemake@input[[
  "list_base_params_static"
]])
list_base_cv_idx <- qs2::qs_read(snakemake@input[["list_base_cv_idx"]])

################################################################################
# Set Spark cluster environmental variables.
Sys.setenv(
  SPARK_CORES_MAX = "64",
  SPARK_EXECUTOR_CORES = "2",
  SPARK_EXECUTOR_MEMORY = "4g",
  SPARK_SHUFFLE_PARTITIONS = "128",
  XGB_NUM_WORKERS = "32",
  XGB_NTHREAD = "2"
)

################################################################################
# Import Spark connection details.
chr_spark_master <- readLines("input/.hidden/chr_spark_local.txt")
chr_spark_home <- readLines("input/.hidden/chr_spark_home.txt")

################################################################################
# Define and sample hyperparameter search grid; split to list.
df_base_params_grid <- expand.grid(
  max_depth = c(8L, 10L),
  min_child_weight = 1,
  eta = 0.2,
  num_round = c(300L, 500L),
  subsample = 1,
  colsample_bytree = 1,
  lambda = c(1, 10, 30)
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
# Fit XGBoost models in Spark; collect full predictions and performance metrics.
list_base_xgb_fit <- fit_xgb_spark(
  master = chr_spark_master,
  home = chr_spark_home,
  workspace = file.path(getwd(), "spark-warehouse"),
  database = "duckdb",
  input = db_train_feat_sptmpl,
  pred = "output/train/pred/base/oof/data/",
  model = "output/model/base/",
  rset = rep(list_base_cv_idx[1], nrow(df_base_params_grid)),
  xvar = list_base_params_static$xvar,
  yvar = list_base_params_static$yvar,
  dvar = list_base_params_static$dvar,
  stage = "base",
  params = df_base_params_grid,
  passthrough = chr_base_passthrough
)

################################################################################
qs2::qs_save(
  list_base_xgb_fit$pred,
  snakemake@output[["db_train_pred_base_oof_sptmpl"]]
)
qs2::qs_save(list_base_xgb_fit$eval, snakemake@output[["dt_base_xgb_eval"]])
qs2::qs_save(
  list_base_xgb_fit$model,
  snakemake@output[["list_base_xgb_model"]]
)
