################################################################################
# Predict and evaluate at permanently withheld monitoring sites.

################################################################################
# Load libraries and source local functions.
library(beethoven)
source("R/spark.R")

################################################################################
# Read test features, split membership, and training preprocessing artifacts.
db_test_feat_split_sptmpl <- qs2::qs_read(
  "output/test/feat/db_test_feat_split_sptmpl.qs"
)
sf_test_sites_split_sp <- qs2::qs_read(
  "output/test/sites/sf_test_sites_split_sp.qs"
)
chr_train_feat_xvar <- qs2::qs_read("output/train/feat/chr_train_feat_xvar.qs")
chr_train_feat_yvar <- qs2::qs_read("output/train/feat/chr_train_feat_yvar.qs")
chr_train_feat_dvar <- qs2::qs_read("output/train/feat/chr_train_feat_dvar.qs")
list_train_feat_fits <- qs2::qs_read(
  "output/train/feat/list_train_feat_fits.qs"
)
list_base_xgb_model <- qs2::qs_read("output/model/base/list_base_xgb_model.qs")
list_meta_xgb_model <- qs2::qs_read("output/model/meta/list_meta_xgb_model.qs")

################################################################################
# Collect test predictors and retain outcomes separately for evaluation only.
dt_test_feat_split_sptmpl <- sedonadb::sd_read_parquet(
  db_test_feat_split_sptmpl
) |>
  sedonadb::sd_collect() |>
  data.table::data.table()
stopifnot(
  nrow(dt_test_feat_split_sptmpl) > 0L,
  setequal(
    unique(dt_test_feat_split_sptmpl$site_id),
    sf_test_sites_split_sp$site_id
  ),
  !anyNA(dt_test_feat_split_sptmpl[, chr_train_feat_dvar, with = FALSE]),
  !anyDuplicated(dt_test_feat_split_sptmpl, by = chr_train_feat_dvar)
)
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
# Extend the saved low-rank fit to new rows without refitting column factors.
# This supports the unscaled c92 fit. Scaling changes need a matching transform.
# For each row, solve against its observed predictors using the fixed V sqrt(D)
# basis and saved lambda. Only missing entries are replaced.
# Outcomes are unused during imputation and prediction.
stopifnot(
  !any(grepl("^biScale", names(attributes(list_train_feat_fits)))),
  nrow(list_train_feat_fits$v) == length(chr_train_feat_xvar)
)
num_impute_lambda <- attr(list_train_feat_fits, "lambda")
stopifnot(
  length(num_impute_lambda) == 1L,
  is.finite(num_impute_lambda),
  num_impute_lambda >= 0
)
lgl_impute_components <- list_train_feat_fits$d > 0
stopifnot(any(lgl_impute_components))
mat_train_feat_basis <- sweep(
  list_train_feat_fits$v[, lgl_impute_components, drop = FALSE],
  2L,
  sqrt(list_train_feat_fits$d[lgl_impute_components]),
  "*"
)
mat_test_feat_impute_sptmpl <- as.matrix(
  dt_test_feat_split_sptmpl[, chr_train_feat_xvar, with = FALSE]
)
stopifnot(
  all(is.finite(mat_train_feat_basis)),
  is.numeric(mat_test_feat_impute_sptmpl),
  !any(is.infinite(mat_test_feat_impute_sptmpl))
)
int_test_missing <- which(rowSums(is.na(mat_test_feat_impute_sptmpl)) > 0L)
list_test_missing <- split(
  int_test_missing,
  apply(
    is.na(mat_test_feat_impute_sptmpl[int_test_missing, , drop = FALSE]),
    1L,
    function(x) paste(which(x), collapse = ",")
  )
)
for (x in list_test_missing) {
  int_missing <- which(is.na(mat_test_feat_impute_sptmpl[x[[1L]], ]))
  int_observed <- setdiff(seq_along(chr_train_feat_xvar), int_missing)
  stopifnot(length(int_observed) > 0L)
  list_basis_svd <- svd(mat_train_feat_basis[int_observed, , drop = FALSE])
  num_basis_weights <- rep(0, length(list_basis_svd$d))
  lgl_basis_rank <- list_basis_svd$d >
    sqrt(.Machine$double.eps) * max(list_basis_svd$d)
  num_basis_weights[lgl_basis_rank] <- list_basis_svd$d[lgl_basis_rank] /
    (list_basis_svd$d[lgl_basis_rank]^2 + num_impute_lambda)
  mat_basis_projection <- tcrossprod(
    sweep(list_basis_svd$u, 2L, num_basis_weights, "*"),
    list_basis_svd$v
  )
  mat_test_scores <- mat_test_feat_impute_sptmpl[
    x,
    int_observed,
    drop = FALSE
  ] %*%
    mat_basis_projection
  mat_test_feat_impute_sptmpl[x, int_missing] <- tcrossprod(
    mat_test_scores,
    mat_train_feat_basis[int_missing, , drop = FALSE]
  )
}
stopifnot(all(is.finite(mat_test_feat_impute_sptmpl)))
data.table::set(
  dt_test_feat_split_sptmpl,
  j = chr_train_feat_xvar,
  value = data.table::as.data.table(mat_test_feat_impute_sptmpl)
)

################################################################################
# Write the prepared test features and publish only this run's Parquet paths.
chr_test_feat_impute_sptmpl <- "output/test/feat/impute"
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
qs2::qs_save(db_test_feat_sptmpl, "output/test/feat/db_test_feat_sptmpl.qs")
rm(dt_test_feat_split_sptmpl, mat_test_feat_impute_sptmpl, list_train_feat_fits)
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
db_test_pred_base_mean_sptmpl <- predict_xgb_spark(
  master = chr_spark_master,
  home = chr_spark_home,
  workspace = file.path(getwd(), "spark-warehouse"),
  database = "duckdb",
  input = db_test_feat_sptmpl,
  models = list_base_xgb_model,
  pred = "output/test/pred/base/mean/data/"
)
qs2::qs_save(
  db_test_pred_base_mean_sptmpl,
  "output/test/pred/base/mean/db_test_pred_base_mean_sptmpl.qs"
)

################################################################################
# Predict meta learners from the base predictions and retained covariates.
db_test_pred_meta_mean_sptmpl <- predict_xgb_spark(
  master = chr_spark_master,
  home = chr_spark_home,
  workspace = file.path(getwd(), "spark-warehouse"),
  database = "duckdb",
  input = db_test_pred_base_mean_sptmpl,
  models = list_meta_xgb_model,
  pred = "output/test/pred/meta/mean/data/"
)
qs2::qs_save(
  db_test_pred_meta_mean_sptmpl,
  "output/test/pred/meta/mean/db_test_pred_meta_mean_sptmpl.qs"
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
# Save evaluation tables and print results for interactive review.
dir.create("output/test/eval/base", recursive = TRUE, showWarnings = FALSE)
dir.create("output/test/eval/meta", recursive = TRUE, showWarnings = FALSE)
qs2::qs_save(dt_test_eval_base, "output/test/eval/base/dt_test_eval_base.qs")
qs2::qs_save(dt_test_eval_meta, "output/test/eval/meta/dt_test_eval_meta.qs")
data.table::fwrite(
  dt_test_eval_base,
  "output/test/eval/base/dt_test_eval_base.csv"
)
data.table::fwrite(
  dt_test_eval_meta,
  "output/test/eval/meta/dt_test_eval_meta.csv"
)
