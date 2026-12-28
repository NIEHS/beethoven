################################################################################
# Generate outer cross validation folds.

################################################################################
# Load libraries and source local functions.
library(beethoven)
library(sedonadb)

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
# Check complete and disjoint site membership within each outer fold.
chr_outer_sites <- sf_train_sites_split_sp$site_id
checkmate::assert_character(
  chr_outer_sites,
  any.missing = FALSE,
  unique = TRUE,
  min.len = 1L
)
checkmate::assert_list(
  list_outer_cv_idx,
  types = "list",
  len = list_base_params_static$k
)
for (k in list_outer_cv_idx) {
  checkmate::assert_character(
    k$analysis,
    any.missing = FALSE,
    unique = TRUE,
    min.len = 1L
  )
  checkmate::assert_character(
    k$assessment,
    any.missing = FALSE,
    unique = TRUE,
    min.len = 1L
  )
  checkmate::assert_disjunct(k$analysis, k$assessment)
  checkmate::assert_set_equal(c(k$analysis, k$assessment), chr_outer_sites)
}

################################################################################
# Check one assessment and K - 1 analysis appearances per training site.
chr_outer_analysis <- unlist(
  lapply(list_outer_cv_idx, "[[", "analysis"),
  use.names = FALSE
)
chr_outer_assessment <- unlist(
  lapply(list_outer_cv_idx, "[[", "assessment"),
  use.names = FALSE
)
int_outer_analysis_count <- tabulate(
  match(chr_outer_analysis, chr_outer_sites),
  nbins = length(chr_outer_sites)
)
int_outer_assessment_count <- tabulate(
  match(chr_outer_assessment, chr_outer_sites),
  nbins = length(chr_outer_sites)
)
checkmate::assert_integer(
  int_outer_analysis_count,
  lower = list_base_params_static$k - 1L,
  upper = list_base_params_static$k - 1L
)
checkmate::assert_integer(int_outer_assessment_count, lower = 1L, upper = 1L)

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
