################################################################################
# Download Koppen Geiger data (.tiff file).

################################################################################
# Load libraries and source local functions.
library(amadeus)

################################################################################
# Import configured variables and inputs.
chr_config_dir <- snakemake@params[["chr_config_dir"]]

################################################################################
list_dl_koppengeiger <- amadeus::download_koppen_geiger(
  data_resolution = "0.0083",
  time_period = "Present",
  directory_to_save = file.path(chr_config_dir, "koppengeiger"),
  acknowledgement = TRUE,
  hash = FALSE,
  remove_zip = FALSE
)

################################################################################
qs2::qs_save(list_dl_koppengeiger, snakemake@output[["list_dl_koppengeiger"]])
