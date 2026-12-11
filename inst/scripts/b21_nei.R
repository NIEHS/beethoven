################################################################################
# Download NEI data (.csv files) for all dates.

################################################################################
# Load libraries and source local functions.
library(amadeus)

################################################################################
# Import configured variables and inputs.
chr_config_dir <- snakemake@params[["chr_config_dir"]]
int_init_years <- qs2::qs_read(snakemake@input[["int_init_years"]])

################################################################################
# Subset to valid NEI-supported years.
int_nei_years <- c(2017, 2020, 2023)

################################################################################
list_dl_nei <- amadeus::download_nei(
  directory_to_save = file.path(chr_config_dir, "nei"),
  year = int_nei_years,
  acknowledgement = TRUE,
  hash = FALSE,
  remove_zip = FALSE
)

################################################################################
qs2::qs_save(list_dl_nei, snakemake@output[["list_dl_nei"]])
