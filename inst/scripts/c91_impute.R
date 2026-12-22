################################################################################
# Impute missing feature data before cross validation.

################################################################################
# Load libraries and source local functions.
library(beethoven)

################################################################################
# Import configured variables and inputs.
db_train_feat_merge_sptmpl <- qs2::qs_read(snakemake@input[[
  "db_train_feat_merge_sptmpl"
]])

################################################################################
# Import full covariate set for missing data imputation.
dt_train_feat_merge_sptmpl <- sedonadb::sd_read_parquet(
  db_train_feat_merge_sptmpl
) |>
  sedonadb::sd_collect() |>
  data.table::data.table()

################################################################################
# Define outcome, drop/ID, and feature variable(s).
chr_train_feat_yvar <- "Sample_Measurement"
chr_train_feat_dvar <- c("site_id", "time")
chr_train_feat_xvar <- setdiff(
  names(dt_train_feat_merge_sptmpl),
  c(chr_train_feat_dvar, chr_train_feat_yvar, "level")
)

################################################################################
# Convert feature variables to matrix.
mat_train_feat_merge_sptmpl <- as.matrix(
  dt_train_feat_merge_sptmpl[, chr_train_feat_xvar, with = FALSE]
)

################################################################################
# Impute missing (flagged NA values) in feature variables.
list_train_feat_impute_sptmpl <- beethoven::impute(
  mat_train_feat_merge_sptmpl,
  trace.it = TRUE,
  type = "svd"
)
list_train_feat_fits <- list_train_feat_impute_sptmpl$fit
mat_train_feat_impute_sptmpl <- list_train_feat_impute_sptmpl$imputed
dt_train_feat_impute_sptmpl <- data.table::copy(dt_train_feat_merge_sptmpl)
dt_train_feat_impute_sptmpl[,
  (chr_train_feat_xvar) := data.table::as.data.table(
    mat_train_feat_impute_sptmpl
  )
]

################################################################################
# Write imputed .parquet files into empty directory.
chr_train_feat_impute_sptmpl <- "output/train/feat/impute"
dir.create(chr_train_feat_impute_sptmpl, recursive = TRUE, showWarnings = FALSE)
chr_train_feat_impute_run_sptmpl <- tempfile(
  "run_",
  tmpdir = chr_train_feat_impute_sptmpl
)
sedonadb::sd_write_parquet(
  dt_train_feat_impute_sptmpl,
  chr_train_feat_impute_run_sptmpl,
  single_file_output = FALSE
)
db_train_feat_impute_sptmpl <- list.files(
  chr_train_feat_impute_run_sptmpl,
  full.names = TRUE,
  pattern = "\\.parquet$"
)

################################################################################
qs2::qs_save(chr_train_feat_yvar, snakemake@output[["chr_train_feat_yvar"]])
qs2::qs_save(chr_train_feat_dvar, snakemake@output[["chr_train_feat_dvar"]])
qs2::qs_save(chr_train_feat_xvar, snakemake@output[["chr_train_feat_xvar"]])
qs2::qs_save(list_train_feat_fits, snakemake@output[["list_train_feat_fits"]])
qs2::qs_save(
  db_train_feat_impute_sptmpl,
  snakemake@output[["db_train_feat_impute_sptmpl"]]
)
