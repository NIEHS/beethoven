################################################################################
# Generate sampled XGBoost configurations for a proof-of-concept run.

################################################################################
# Import configured variables and inputs.
int_base_iter <- snakemake@params[["int_base_iter"]]
int_base_iter <- 1L

################################################################################
# Set candidates and random seed.
int_base_candidates <- 4L
int_base_seed <- 20260906L

################################################################################
# Keep trees shallow and boosting runs short while exercising candidate tuning.
df_base_params_grid <- expand.grid(
  max_depth = c(2L, 3L),
  min_child_weight = 1,
  eta = c(0.1, 0.2),
  num_round = c(5L, 10L),
  subsample = c(0.2, 0.3),
  colsample_bytree = 0.5,
  lambda = 1,
  KEEP.OUT.ATTRS = FALSE
)
checkmate::assert_true(
  int_base_iter * int_base_candidates <= nrow(df_base_params_grid)
)

################################################################################
# Sample distinct configurations and reuse them across outer and inner folds.
set.seed(int_base_seed)
int_base_sample <- sample.int(
  nrow(df_base_params_grid),
  size = int_base_iter * int_base_candidates,
  replace = FALSE
)
df_base_params_sample <- df_base_params_grid[int_base_sample, , drop = FALSE]
list_base_params_grid <- stats::setNames(
  lapply(seq_len(int_base_iter), function(x) {
    int_rows <- seq_len(int_base_candidates) + (x - 1L) * int_base_candidates
    df_base_params_sample[int_rows, , drop = FALSE]
  }),
  sprintf("base_%03d", seq_len(int_base_iter))
)

################################################################################
# Save the sampled configurations for base fitting.
dir.create(
  dirname(snakemake@output[["list_base_params_grid"]]),
  recursive = TRUE,
  showWarnings = FALSE
)
qs2::qs_save(
  list_base_params_grid,
  snakemake@output[["list_base_params_grid"]]
)
