################################################################################
# Generate outer cross validation folds.

################################################################################
# Load libraries and source local functions.
library(beethoven)

################################################################################
# Import configured variables and inputs.
db_train_feat_split_sptmpl <- qs2::qs_read(snakemake@input[[
  "db_train_feat_split_sptmpl"
]])
chr_train_feat_yvar <- qs2::qs_read(snakemake@input[["chr_train_feat_yvar"]])
chr_train_feat_dvar <- qs2::qs_read(snakemake@input[["chr_train_feat_dvar"]])
chr_train_feat_xvar <- qs2::qs_read(snakemake@input[["chr_train_feat_xvar"]])
sf_train_sites_split_sp <- qs2::qs_read(snakemake@input[[
  "sf_train_sites_split_sp"
]])

################################################################################
# Define common parameters across all base learner models.
list_base_params_static <- list(
  yvar = chr_train_feat_yvar,
  xvar = chr_train_feat_xvar,
  dvar = chr_train_feat_dvar,
  metric = "mae",
  k = 5L,
  j = 4L,
  crs = 5070L,
  cellsize = 100000,
  buffer = 50000
)

################################################################################
# Project AQS site locations to meter-based coordinate reference system.
sf_train_sites_5070_sp <- sf::st_transform(
  sf_train_sites_split_sp,
  crs = list_base_params_static$crs
)

################################################################################
# Generate spatial v-fold rset objects with pre-defined cell sizes and buffers.
set.seed(20260904)
rset_outer_cv_sp <- spatialsample::spatial_block_cv(
  sf_train_sites_5070_sp,
  v = list_base_params_static$k,
  cellsize = list_base_params_static$cellsize,
  square = TRUE,
  radius = NULL
)

################################################################################
# Extract training and assessment site IDs for each outer fold.
list_outer_cv_idx <- stats::setNames(
  lapply(
    rset_outer_cv_sp$splits,
    function(x) {
      list(
        analysis = rsample::analysis(x)$site_id,
        assessment = rsample::assessment(x)$site_id
      )
    }
  ),
  rset_outer_cv_sp$id
)

################################################################################
# Check complete outer-fold coverage and disjoint site membership.
beethoven::assert_cv_folds(
  folds = list_outer_cv_idx,
  sites = sf_train_sites_split_sp$site_id,
  v = list_base_params_static$k
)

################################################################################
# Save outer-fold parameters and site indices separately from fitted-model CV.
dir.create(
  dirname(snakemake@output[["list_outer_cv_idx"]]),
  recursive = TRUE,
  showWarnings = FALSE
)
qs2::qs_save(
  list_base_params_static,
  snakemake@output[["list_base_params_static"]]
)
qs2::qs_save(list_outer_cv_idx, snakemake@output[["list_outer_cv_idx"]])
