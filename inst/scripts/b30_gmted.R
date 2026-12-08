################################################################################
# Download GMTED data (_grd files).

################################################################################
# Load libraries and source local functions.
library(amadeus)

################################################################################
# Import configured variables and inputs.
chr_config_dir <- snakemake@params[["chr_config_dir"]]

################################################################################
# Define GMTED variables and iteration vector.
chr_iter_gmted <- c(
  "Breakline Emphasis",
  "Systematic Subsample",
  "Median Statistic",
  "Minimum Statistic",
  "Mean Statistic",
  "Maximum Statistic",
  "Standard Deviation Statistic"
)

################################################################################
int_ndaemons <- length(chr_iter_gmted)
mirai::daemons(int_ndaemons)
list_dl_gmted <- amadeus::download_gmted(
  statistic = chr_iter_gmted,
  resolution = "7.5 arc-seconds",
  directory_to_save = file.path(chr_config_dir, "gmted"),
  acknowledgement = TRUE,
  hash = FALSE,
  remove_zip = FALSE
)
mirai::daemons(0)

################################################################################
qs2::qs_save(list_dl_gmted, snakemake@output[["list_dl_gmted"]])
