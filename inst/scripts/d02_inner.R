################################################################################
# Generate inner cross validation folds.

################################################################################
# Load libraries and source local functions.
library(beethoven)

################################################################################
# Import configured variables and inputs.
list_base_params_static <- qs2::qs_read(snakemake@input[[
  "list_base_params_static"
]])
list_outer_cv_idx <- qs2::qs_read(snakemake@input[["list_outer_cv_idx"]])
sf_train_sites_split_sp <- qs2::qs_read(snakemake@input[[
  "sf_train_sites_split_sp"
]])

################################################################################
# Project AQS site locations to meter-based coordinate reference system.
sf_train_sites_5070_sp <- sf::st_transform(
  sf_train_sites_split_sp,
  crs = list_base_params_static$crs
)

################################################################################
# Partition each outer training set into inner spatial folds.
# All learners and hyperparameter candidates reuse these site assignments.
set.seed(20260905)
list_inner_cv_idx <- lapply(
  list_outer_cv_idx,
  function(x) {
    sf_outer_analysis_sp <- sf_train_sites_5070_sp[
      sf_train_sites_5070_sp$site_id %in% x$analysis,
    ]
    rset_inner_cv_sp <- spatialsample::spatial_block_cv(
      sf_outer_analysis_sp,
      v = list_base_params_static$j,
      cellsize = list_base_params_static$cellsize,
      buffer = list_base_params_static$buffer,
      square = TRUE,
      radius = NULL
    )
    stats::setNames(
      lapply(
        rset_inner_cv_sp$splits,
        function(y) {
          list(
            analysis = rsample::analysis(y)$site_id,
            assessment = rsample::assessment(y)$site_id
          )
        }
      ),
      rset_inner_cv_sp$id
    )
  }
)

################################################################################
# Check inner coverage while permitting analysis exclusions from buffering.
for (chr_outer_fold in names(list_outer_cv_idx)) {
  beethoven::assert_cv_folds(
    folds = list_inner_cv_idx[[chr_outer_fold]],
    sites = list_outer_cv_idx[[chr_outer_fold]]$analysis,
    v = list_base_params_static$j,
    allow_excluded = !is.null(list_base_params_static$buffer)
  )
}

################################################################################
# Save inner site indices, indexed first by outer fold and then by inner fold.
dir.create(
  dirname(snakemake@output[["list_inner_cv_idx"]]),
  recursive = TRUE,
  showWarnings = FALSE
)
qs2::qs_save(list_inner_cv_idx, snakemake@output[["list_inner_cv_idx"]])
