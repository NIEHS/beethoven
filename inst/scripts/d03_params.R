################################################################################
# Generate sampled XGBoost configurations for nested base learner tuning.

################################################################################
# Import configured variables and inputs.
int_base_iter <- snakemake@params[["int_base_iter"]]
int_base_iter <- 1L

################################################################################
# Set candidates and random seed.
int_base_candidates <- 5L
int_base_seed <- 20260906L

################################################################################
# Compare tree depth, learning rate, and regularization across five candidates.
df_base_params_grid <- data.frame(
  max_depth = c(4L, 6L, 7L, 6L, 6L),
  min_child_weight = c(10, 10, 10, 10, 100),
  eta = c(0.1, 0.1, 0.1, 0.05, 0.1),
  num_round = c(200L, 200L, 200L, 400L, 200L),
  subsample = 0.7,
  colsample_bytree = 0.7,
  lambda = c(10, 10, 10, 10, 30)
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
