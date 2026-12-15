################################################################################
# Download TRI data (.csv files) for all dates.

################################################################################
# Load libraries and source local functions.
library(amadeus)

################################################################################
# Import configured variables and inputs.
chr_config_dir <- snakemake@params[["chr_config_dir"]]
int_init_years <- qs2::qs_read(snakemake@input[["int_init_years"]])

################################################################################
list_dl_tri <- amadeus::download_tri(
  jurisdiction = "US",
  directory_to_save = file.path(chr_config_dir, "tri"),
  year = int_init_years,
  acknowledgement = TRUE,
  hash = FALSE
)

################################################################################
qs2::qs_save(list_dl_tri, snakemake@output[["list_dl_tri"]])
