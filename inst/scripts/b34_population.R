################################################################################
# Download Population data (GeoTIFF files).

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
list_dl_population <- amadeus::download_population(
  data_resolution = "30 second",
  data_format = "GeoTIFF",
  year = "2020",
  nasa_earth_data_token = chr_nasa_earthdata_token,
  directory_to_save = file.path(chr_config_dir, "population"),
  acknowledgement = TRUE,
  hash = FALSE,
  remove_zip = FALSE
)

################################################################################
qs2::qs_save(list_dl_population, snakemake@output[["list_dl_population"]])
