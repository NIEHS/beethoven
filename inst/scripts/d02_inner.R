################################################################################
# Generate inner cross validation folds.

################################################################################
# Load libraries and source local functions.
library(beethoven)
library(sedonadb)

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
