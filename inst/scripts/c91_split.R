################################################################################
# Split data into true training and testing datasets.

################################################################################
# Load libraries and source local functions.
library(beethoven)

################################################################################
# Import configured variables and inputs.
sf_train_sites_sp <- qs2::qs_read(snakemake@input[["sf_train_sites_sp"]])
db_train_feat_merge_sptmpl <- qs2::qs_read(snakemake@input[[
  "db_train_feat_merge_sptmpl"
]])

################################################################################
# Import full covariate set.
dt_train_feat_merge_sptmpl <- sedonadb::sd_read_parquet(
  db_train_feat_merge_sptmpl
) |>
  sedonadb::sd_collect() |>
  data.table::data.table()

################################################################################
# Project AQS site locations to meter-based coordinate reference system.
sf_train_sites_5070_sp <- sf::st_transform(
  sf_train_sites_sp,
  crs = 5070L
)

################################################################################
# Generate spatial partitions and retain one training/test split.
set.seed(20260904)
rset_train_sites_split_sp <- spatialsample::spatial_block_cv(
  sf_train_sites_5070_sp,
  v = 5L,
  repeats = 1L,
  cellsize = 100000,
  square = TRUE,
  radius = NULL
)

################################################################################
# Extract retained training sites and withheld test sites.
int_train_sites_split_index <- sample.int(
  nrow(rset_train_sites_split_sp),
  size = 1L
)
split_train_sites_sp <- rset_train_sites_split_sp$splits[[
  int_train_sites_split_index
]]
sf_train_sites_split_sp <- rsample::analysis(split_train_sites_sp)
sf_test_sites_split_sp <- rsample::assessment(split_train_sites_sp)

################################################################################
# Ensure training and testing sets do not overlap.
checkmate::assert_integer(
  length(
    intersect(
      sf_train_sites_split_sp$site_id,
      sf_test_sites_split_sp$site_id
    )
  ),
  0L
)

################################################################################
# Write training data to .parquet files.
dt_train_feat_split_sptmpl <- dt_train_feat_merge_sptmpl |>
  dplyr::filter(site_id %in% sf_train_sites_split_sp$site_id)
chr_train_feat_split_sptmpl <- "output/train/feat/split"
dir.create(chr_train_feat_split_sptmpl, recursive = TRUE, showWarnings = FALSE)
chr_train_feat_split_run_sptmpl <- tempfile(
  "run_",
  tmpdir = chr_train_feat_split_sptmpl
)
sedonadb::sd_write_parquet(
  dt_train_feat_split_sptmpl,
  chr_train_feat_split_run_sptmpl,
  single_file_output = FALSE
)
db_train_feat_split_sptmpl <- list.files(
  chr_train_feat_split_run_sptmpl,
  full.names = TRUE,
  pattern = "\\.parquet$"
)

################################################################################
# Write testing data to .parquet files.
dt_test_feat_split_sptmpl <- dt_train_feat_merge_sptmpl |>
  dplyr::filter(site_id %in% sf_test_sites_split_sp$site_id)
chr_test_feat_split_sptmpl <- "output/test/feat/split"
dir.create(chr_test_feat_split_sptmpl, recursive = TRUE, showWarnings = FALSE)
chr_test_feat_split_run_sptmpl <- tempfile(
  "run_",
  tmpdir = chr_test_feat_split_sptmpl
)
sedonadb::sd_write_parquet(
  dt_test_feat_split_sptmpl,
  chr_test_feat_split_run_sptmpl,
  single_file_output = FALSE
)
db_test_feat_split_sptmpl <- list.files(
  chr_test_feat_split_run_sptmpl,
  full.names = TRUE,
  pattern = "\\.parquet$"
)

################################################################################
qs2::qs_save(
  db_train_feat_split_sptmpl,
  snakemake@output[["db_train_feat_split_sptmpl"]]
)
qs2::qs_save(
  sf_train_sites_split_sp,
  snakemake@output[["sf_train_sites_split_sp"]]
)
qs2::qs_save(
  db_test_feat_split_sptmpl,
  snakemake@output[["db_test_feat_split_sptmpl"]]
)
qs2::qs_save(
  sf_test_sites_split_sp,
  snakemake@output[["sf_test_sites_split_sp"]]
)
