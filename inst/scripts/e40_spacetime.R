################################################################################
# Calculate hourly spacetime covariates at H3 grid locations.

################################################################################
# Load libraries and source local functions.
library(beethoven)

################################################################################
# Import configured variables and inputs.
chr_init_dates <- qs2::qs_read(snakemake@input[["chr_init_dates"]])
list_grid_index_tmpl <- qs2::qs_read(snakemake@input[["list_grid_index_tmpl"]])
chr_grid_stamp_tmpl <- qs2::qs_read(snakemake@input[["chr_grid_stamp_tmpl"]])
sf_grid_sites_sp <- qs2::qs_read(snakemake@input[["sf_grid_sites_sp"]])

################################################################################
# Reuse derived batches only while their sites and full trend period match.
chr_grid_feat_spacetime_request_sptmpl <- file.path(
  "output/grid/feat/spacetime",
  "list_grid_feat_spacetime_request_sptmpl.qs"
)
list_grid_feat_spacetime_request_sptmpl <- list(
  sites = sf_grid_sites_sp,
  dates = sort(unique(chr_init_dates))
)
lgl_request_matches <- file.exists(chr_grid_feat_spacetime_request_sptmpl) &&
  identical(
    qs2::qs_read(chr_grid_feat_spacetime_request_sptmpl),
    list_grid_feat_spacetime_request_sptmpl
  )

################################################################################
# Fixed trend reference: full-period start and exclusive end.
date_trend <- as.Date(beethoven::fl_dates(chr_init_dates))
date_trend[2] <- date_trend[2] + 1

################################################################################
# Calculate and write each initialized batch.
list_grid_feat_spacetime_sptmpl <- lapply(
  seq_along(list_grid_index_tmpl),
  function(x) {
    chr_parquet <- file.path(
      "output/grid/feat/spacetime",
      paste0("spacetime_", chr_grid_stamp_tmpl[x], ".parquet")
    )
    if (lgl_request_matches && file.exists(chr_parquet)) {
      message("Skipping spacetime batch: ", chr_grid_stamp_tmpl[x])
    } else {
      message(
        "Calculating spacetime batch ",
        x,
        "/",
        length(list_grid_index_tmpl)
      )
      chr_batch_dates <- unique(
        substr(list_grid_index_tmpl[[x]], 1L, 10L)
      )
      beethoven::calculate_spacetime(
        locs = sf_grid_sites_sp,
        date = chr_batch_dates,
        hour = 0:23,
        trend = date_trend,
        output = chr_parquet,
        overwrite = TRUE
      )
    }
    chr_parquet
  }
)
names(list_grid_feat_spacetime_sptmpl) <- chr_grid_stamp_tmpl

################################################################################
# Save the named list of batch paths.
qs2::qs_save(
  list_grid_feat_spacetime_sptmpl,
  snakemake@output[["db_grid_feat_spacetime_sptmpl"]]
)
qs2::qs_save(
  list_grid_feat_spacetime_request_sptmpl,
  chr_grid_feat_spacetime_request_sptmpl
)
