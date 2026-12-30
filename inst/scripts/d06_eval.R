################################################################################
# Evaluate saved predictions at monitoring sites withheld from model fitting.

################################################################################
# Load libraries.
library(beethoven)

################################################################################
# Read validation observations, saved predictions, and final model metadata.
db_test_feat_split_sptmpl <- qs2::qs_read(
  snakemake@input[["db_test_feat_split_sptmpl"]]
)
sf_test_sites_split_sp <- qs2::qs_read(
  snakemake@input[["sf_test_sites_split_sp"]]
)
chr_train_feat_yvar <- qs2::qs_read(snakemake@input[["chr_train_feat_yvar"]])
chr_train_feat_dvar <- qs2::qs_read(snakemake@input[["chr_train_feat_dvar"]])
list_base_xgb_model <- qs2::qs_read(snakemake@input[["list_base_xgb_model"]])
list_meta_xgb_model <- qs2::qs_read(snakemake@input[["list_meta_xgb_model"]])
db_test_pred_base_mean_sptmpl <- qs2::qs_read(snakemake@input[[
  "db_test_pred_base_mean_sptmpl"
]])
db_test_pred_meta_mean_sptmpl <- qs2::qs_read(snakemake@input[[
  "db_test_pred_meta_mean_sptmpl"
]])

################################################################################
# Collect only validation identifiers and observed outcomes for evaluation.
dt_test_obs_aqs_sptmpl <- sedonadb::sd_read_parquet(
  db_test_feat_split_sptmpl
) |>
  sedonadb::sd_select(tidyselect::all_of(c(
    chr_train_feat_dvar,
    chr_train_feat_yvar
  ))) |>
  sedonadb::sd_collect() |>
  data.table::data.table()
checkmate::assert_set_equal(
  unique(dt_test_obs_aqs_sptmpl$site_id),
  sf_test_sites_split_sp$site_id
)
checkmate::assert_true(
  !anyDuplicated(dt_test_obs_aqs_sptmpl, by = chr_train_feat_dvar)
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
