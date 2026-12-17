################################################################################
# Predict and evaluate at permanently withheld monitoring sites.

################################################################################
# Load libraries.
library(beethoven)

################################################################################
# Read test features, split membership, and training preprocessing artifacts.
db_test_feat_split_sptmpl <- qs2::qs_read(
  snakemake@input[["db_test_feat_split_sptmpl"]]
)
sf_test_sites_split_sp <- qs2::qs_read(
  snakemake@input[["sf_test_sites_split_sp"]]
)
chr_train_feat_xvar <- qs2::qs_read(snakemake@input[["chr_train_feat_xvar"]])
chr_train_feat_yvar <- qs2::qs_read(snakemake@input[["chr_train_feat_yvar"]])
chr_train_feat_dvar <- qs2::qs_read(snakemake@input[["chr_train_feat_dvar"]])
list_train_feat_fits <- qs2::qs_read(
  snakemake@input[["list_train_feat_fits"]]
)
list_base_xgb_model <- qs2::qs_read(snakemake@input[["list_base_xgb_model"]])
list_meta_xgb_model <- qs2::qs_read(snakemake@input[["list_meta_xgb_model"]])

################################################################################
# Collect test predictors and retain outcomes separately for evaluation only.
dt_test_feat_split_sptmpl <- sedonadb::sd_read_parquet(
  db_test_feat_split_sptmpl
) |>
  sedonadb::sd_collect() |>
  data.table::data.table()
dt_test_obs_aqs_sptmpl <- dt_test_feat_split_sptmpl[,
  c(chr_train_feat_dvar, chr_train_feat_yvar),
  with = FALSE
]
data.table::set(
  dt_test_feat_split_sptmpl,
  j = chr_train_feat_yvar,
  value = NULL
)

################################################################################
# Impute withheld predictors using the saved training column factors.
list_test_feat_impute_sptmpl <- beethoven::impute(
  as.matrix(dt_test_feat_split_sptmpl[, chr_train_feat_xvar, with = FALSE]),
  fit = list_train_feat_fits
)
data.table::set(
  dt_test_feat_split_sptmpl,
  j = chr_train_feat_xvar,
  value = data.table::as.data.table(list_test_feat_impute_sptmpl$imputed)
)

################################################################################
# Write the prepared test features and publish only this run's Parquet paths.
chr_test_feat_impute_sptmpl <- file.path(
  dirname(snakemake@output[["db_test_feat_sptmpl"]]),
  "impute"
)
dir.create(chr_test_feat_impute_sptmpl, recursive = TRUE, showWarnings = FALSE)
chr_test_feat_impute_run_sptmpl <- tempfile(
  "run_",
  tmpdir = chr_test_feat_impute_sptmpl
)
sedonadb::sd_write_parquet(
  dt_test_feat_split_sptmpl,
  chr_test_feat_impute_run_sptmpl,
  single_file_output = FALSE
)
db_test_feat_sptmpl <- list.files(
  chr_test_feat_impute_run_sptmpl,
  full.names = TRUE,
  pattern = "\\.parquet$"
)
qs2::qs_save(db_test_feat_sptmpl, snakemake@output[["db_test_feat_sptmpl"]])
rm(
  dt_test_feat_split_sptmpl,
  list_test_feat_impute_sptmpl,
  list_train_feat_fits
)
gc()

################################################################################
# Use the saved models with the same Spark settings as model fitting.
Sys.setenv(
  SPARK_CORES_MAX = "64",
  SPARK_EXECUTOR_CORES = "2",
  SPARK_EXECUTOR_MEMORY = "4g",
  SPARK_SHUFFLE_PARTITIONS = "128",
  XGB_NUM_WORKERS = "32",
  XGB_NTHREAD = "2"
)
chr_spark_master <- readLines("input/.hidden/chr_spark_local.txt")
chr_spark_home <- readLines("input/.hidden/chr_spark_home.txt")

################################################################################
# Predict base learners, averaging folds and retaining meta passthrough inputs.
db_test_pred_base_mean_sptmpl <- beethoven::predict_xgb_spark(
  master = chr_spark_master,
  home = chr_spark_home,
  workspace = file.path(getwd(), "spark-warehouse"),
  database = "duckdb",
  input = db_test_feat_sptmpl,
  models = list_base_xgb_model,
  pred = file.path(
    dirname(snakemake@output[["db_test_pred_base_mean_sptmpl"]]),
    "data"
  )
)
qs2::qs_save(
  db_test_pred_base_mean_sptmpl,
  snakemake@output[["db_test_pred_base_mean_sptmpl"]]
)

################################################################################
# Predict meta learners from the base predictions and retained covariates.
db_test_pred_meta_mean_sptmpl <- beethoven::predict_xgb_spark(
  master = chr_spark_master,
  home = chr_spark_home,
  workspace = file.path(getwd(), "spark-warehouse"),
  database = "duckdb",
  input = db_test_pred_base_mean_sptmpl,
  models = list_meta_xgb_model,
  pred = file.path(
    dirname(snakemake@output[["db_test_pred_meta_mean_sptmpl"]]),
    "data"
  )
)
qs2::qs_save(
  db_test_pred_meta_mean_sptmpl,
  snakemake@output[["db_test_pred_meta_mean_sptmpl"]]
)

################################################################################
# Evaluate each learner and the equal-weight ensemble for each model stage.
# Match observations by site/time, not row order. R2 is 1 - SSE/SST.
list_test_pred <- list(
  base = list(
    input = db_test_pred_base_mean_sptmpl,
    prediction = unique(list_base_xgb_model$index$prediction)
  ),
  meta = list(
    input = db_test_pred_meta_mean_sptmpl,
    prediction = unique(list_meta_xgb_model$index$prediction)
  )
)
list_test_eval <- lapply(names(list_test_pred), function(x) {
  chr_predictions <- list_test_pred[[x]]$prediction
  dt_test_pred_sptmpl <- sedonadb::sd_read_parquet(list_test_pred[[x]]$input) |>
    sedonadb::sd_select(tidyselect::all_of(c(
      chr_train_feat_dvar,
      chr_predictions
    ))) |>
    sedonadb::sd_collect() |>
    data.table::data.table()
  stopifnot(
    nrow(dt_test_pred_sptmpl) == nrow(dt_test_obs_aqs_sptmpl),
    !anyDuplicated(dt_test_pred_sptmpl, by = chr_train_feat_dvar),
    nrow(dt_test_obs_aqs_sptmpl[
      !dt_test_pred_sptmpl,
      on = chr_train_feat_dvar
    ]) ==
      0L
  )
  chr_ensemble <- paste0(x, "_mean")
  data.table::set(
    dt_test_pred_sptmpl,
    j = chr_ensemble,
    value = rowMeans(as.matrix(
      dt_test_pred_sptmpl[, chr_predictions, with = FALSE]
    ))
  )
  dt_test_eval_sptmpl <- merge(
    dt_test_obs_aqs_sptmpl,
    dt_test_pred_sptmpl,
    by = chr_train_feat_dvar,
    all.x = TRUE,
    sort = FALSE
  )
  data.table::rbindlist(lapply(c(chr_predictions, chr_ensemble), function(y) {
    num_observed <- dt_test_eval_sptmpl[[chr_train_feat_yvar]]
    num_predicted <- dt_test_eval_sptmpl[[y]]
    lgl_valid <- is.finite(num_observed) & is.finite(num_predicted)
    num_observed <- num_observed[lgl_valid]
    num_error <- num_predicted[lgl_valid] - num_observed
    num_sst <- sum((num_observed - mean(num_observed))^2)
    data.frame(
      stage = x,
      learner = y,
      n_total = nrow(dt_test_eval_sptmpl),
      n = sum(lgl_valid),
      n_missing = sum(!lgl_valid),
      n_sites = length(unique(dt_test_eval_sptmpl$site_id[lgl_valid])),
      rmse = if (any(lgl_valid)) sqrt(mean(num_error^2)) else NA_real_,
      mae = if (any(lgl_valid)) mean(abs(num_error)) else NA_real_,
      bias = if (any(lgl_valid)) mean(num_error) else NA_real_,
      r2 = if (num_sst > 0) 1 - sum(num_error^2) / num_sst else NA_real_
    )
  }))
})
names(list_test_eval) <- names(list_test_pred)
dt_test_eval_base <- list_test_eval$base
dt_test_eval_meta <- list_test_eval$meta

################################################################################
# Save evaluation tables to the declared workflow outputs.
dir.create(
  dirname(snakemake@output[["dt_test_eval_base"]]),
  recursive = TRUE,
  showWarnings = FALSE
)
dir.create(
  dirname(snakemake@output[["dt_test_eval_meta"]]),
  recursive = TRUE,
  showWarnings = FALSE
)
qs2::qs_save(dt_test_eval_base, snakemake@output[["dt_test_eval_base"]])
qs2::qs_save(dt_test_eval_meta, snakemake@output[["dt_test_eval_meta"]])
data.table::fwrite(
  dt_test_eval_base,
  snakemake@output[["dt_test_eval_base_csv"]]
)
data.table::fwrite(
  dt_test_eval_meta,
  snakemake@output[["dt_test_eval_meta_csv"]]
)
