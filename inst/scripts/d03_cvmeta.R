################################################################################
# Implement spatiotemporal cross validation schema.

################################################################################
# Load libraries and source local functions.
library(beethoven)

################################################################################
# Import configured variables and inputs.
list_base_params_static <- qs2::qs_read(snakemake@input[[
  "list_base_params_static"
]])
sf_train_sites_split_sp <- qs2::qs_read(snakemake@input[[
  "sf_train_sites_split_sp"
]])
int_meta_iter <- snakemake@params[["int_meta_iter"]]
int_meta_iter <- 2L

################################################################################
# Project AQS site locations to meter-based coordinate reference system.
sf_train_sites_5070_sp <- sf::st_transform(
  sf_train_sites_split_sp,
  crs = list_base_params_static$crs
)

################################################################################
# Generate spatial v-fold rset objects with pre-defined cell sizes and buffers.
rset_meta_cv_sp <- spatialsample::spatial_block_cv(
  sf_train_sites_5070_sp,
  v = list_base_params_static$v,
  repeats = int_meta_iter,
  cellsize = list_base_params_static$cellsize,
  buffer = list_base_params_static$buffer,
  square = TRUE,
  radius = NULL
)

################################################################################
# Extract site_id per repeat and fold for pass to Spark in model train/test/fit.
list_meta_cv_idx <- lapply(
  split(seq_len(nrow(rset_meta_cv_sp)), rset_meta_cv_sp$id),
  function(x) {
    stats::setNames(
      lapply(
        x,
        function(y) {
          split_y <- rset_meta_cv_sp$splits[[y]]
          list(
            analysis = rsample::analysis(split_y)$site_id,
            assessment = rsample::assessment(split_y)$site_id
          )
        }
      ),
      rset_meta_cv_sp$id2[x]
    )
  }
)

################################################################################
qs2::qs_save(list_meta_cv_idx, snakemake@output[["list_meta_cv_idx"]])
