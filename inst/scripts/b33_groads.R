################################################################################
# Download gRoads data (.gdb geodatabase).

################################################################################
# Load libraries and source local functions.
library(amadeus)

################################################################################
# Import configured variables and inputs.
chr_config_dir <- snakemake@params[["chr_config_dir"]]

################################################################################
# Import NASA EarthData Token.
chr_nasa_earthdata_token <- readLines(
  "input/.hidden/chr_nasa_earthdata_token.txt"
)

################################################################################
list_dl_groads <- amadeus::download_groads(
  data_region = "Americas",
  data_format = "Geodatabase",
  nasa_earth_data_token = chr_nasa_earthdata_token,
  directory_to_save = file.path(chr_config_dir, "groads"),
  acknowledgement = TRUE,
  hash = FALSE,
  remove_zip = FALSE
)

################################################################################
qs2::qs_save(list_dl_groads, snakemake@output[["list_dl_groads"]])
