################################################################################
# Derive calendar dates, years, and date chunks from the configured date range.

################################################################################
# Load libraries and source local functions.
library(amadeus)

################################################################################
# Import configured variables and inputs.
chr_config_datestart <- snakemake@params[["chr_config_datestart"]]
chr_config_dateend <- snakemake@params[["chr_config_dateend"]]

################################################################################
# Full date range as character.
chr_init_dates <- amadeus::sequence_dates(
  c(chr_config_datestart, chr_config_dateend),
  hyphen = TRUE
)

################################################################################
# All included years as integers.
int_init_years <- unique(lubridate::year(chr_init_dates))

################################################################################
# Chunks of 100 sequential dates for parallelization. Chunks include only dates
# within the same year to adhere to {amadeus::download_modis} requirements.
list_init_dates <- beethoven::split_dates(
  dates = beethoven::fl_dates(chr_init_dates),
  n = 100,
  year = TRUE
)

################################################################################
# Chunks of 100 sequential dates in Julian format (YYYYJJJ)
list_init_datesj <- lapply(
  list_init_dates,
  function(x) format(as.Date(x), "%Y%j")
)

################################################################################
qs2::qs_save(chr_init_dates, snakemake@output[["chr_init_dates"]])
qs2::qs_save(int_init_years, snakemake@output[["int_init_years"]])
qs2::qs_save(list_init_dates, snakemake@output[["list_init_dates"]])
qs2::qs_save(list_init_datesj, snakemake@output[["list_init_datesj"]])
