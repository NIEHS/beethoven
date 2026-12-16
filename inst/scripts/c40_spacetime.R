################################################################################
# Calculate spacetime covariates at AQS locations in initialized time batches.

################################################################################
# Load libraries.
library(beethoven)

################################################################################
# Import configured inputs.
chr_init_dates <- qs2::qs_read(snakemake@input[["chr_init_dates"]])
list_feat_index_tmpl <- qs2::qs_read(snakemake@input[["list_feat_index_tmpl"]])
chr_feat_stamp_tmpl <- qs2::qs_read(snakemake@input[["chr_feat_stamp_tmpl"]])
sf_train_sites_sp <- qs2::qs_read(snakemake@input[["sf_train_sites_sp"]])

################################################################################
# Reuse derived batches only while their sites and full trend period match.
chr_train_feat_spacetime_request_sptmpl <- file.path(
  "output/train/feat/spacetime",
  "list_train_feat_spacetime_request_sptmpl.qs"
)
list_train_feat_spacetime_request_sptmpl <- list(
  sites = sf_train_sites_sp,
  dates = sort(unique(chr_init_dates))
)
lgl_request_matches <- file.exists(chr_train_feat_spacetime_request_sptmpl) &&
  identical(
    qs2::qs_read(chr_train_feat_spacetime_request_sptmpl),
    list_train_feat_spacetime_request_sptmpl
  )

################################################################################
# Fixed trend reference: full-period start and exclusive end.
date_trend <- as.Date(beethoven::fl_dates(chr_init_dates))
date_trend[2] <- date_trend[2] + 1

################################################################################
# Calculate and write each initialized batch.
list_train_feat_spacetime_sptmpl <- lapply(
  seq_along(list_feat_index_tmpl),
  function(i) {
    chr_parquet <- file.path(
      "output/train/feat/spacetime",
      paste0("spacetime_", chr_feat_stamp_tmpl[i], ".parquet")
    )
    if (lgl_request_matches && file.exists(chr_parquet)) {
      message("Skipping spacetime batch: ", chr_feat_stamp_tmpl[i])
    } else {
      message(
        "Calculating spacetime batch ",
        i,
        "/",
        length(list_feat_index_tmpl)
      )
      chr_batch_dates <- unique(
        substr(list_feat_index_tmpl[[i]], 1L, 10L)
      )
      beethoven::calculate_spacetime(
        locs = sf_train_sites_sp,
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
names(list_train_feat_spacetime_sptmpl) <- chr_feat_stamp_tmpl

################################################################################
# Save the named list of batch paths.
qs2::qs_save(
  list_train_feat_spacetime_sptmpl,
  snakemake@output[["db_train_feat_spacetime_sptmpl"]]
)
qs2::qs_save(
  list_train_feat_spacetime_request_sptmpl,
  chr_train_feat_spacetime_request_sptmpl
)
