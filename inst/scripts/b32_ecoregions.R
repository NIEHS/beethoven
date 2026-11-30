################################################################################
# Download Ecoregions data (shapefiles).

################################################################################
# Load libraries and source local functions.
library(amadeus)

################################################################################
# Import configured variables and inputs.
chr_config_dir <- snakemake@params[["chr_config_dir"]]

################################################################################
list_dl_ecoregions <- amadeus::download_ecoregion(
  directory_to_save = file.path(chr_config_dir, "ecoregions"),
  acknowledgement = TRUE,
  hash = FALSE,
  remove_zip = FALSE
)

################################################################################
qs2::qs_save(list_dl_ecoregions, snakemake@output[["list_dl_ecoregions"]])
