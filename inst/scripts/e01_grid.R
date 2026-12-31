################################################################################
# Merge spatial only H3 grid locations with full temporal range hours.

################################################################################
# Load libraries and source local functions.
library(data.table)

################################################################################
# Import configured variables and inputs.
dt_grid_sites_sp <- qs2::qs_read(snakemake@input[["dt_grid_sites_sp"]])
list_grid_index_tmpl <- qs2::qs_read(snakemake@input[["list_grid_index_tmpl"]])
chr_grid_stamp_tmpl <- qs2::qs_read(snakemake@input[["chr_grid_stamp_tmpl"]])

################################################################################
# Expand and write all grid sites within each initialized time batch.
list_grid_index_sptmpl <- lapply(
  seq_along(list_grid_index_tmpl),
  function(x) {
    message("Writing grid index batch ", x, "/", length(list_grid_index_tmpl))
    dt_grid_index_keys_sptmpl <- data.table::data.table(
      expand.grid(
        site_id = dt_grid_sites_sp$site_id,
        time = as.POSIXct(
          list_grid_index_tmpl[[x]],
          format = "%Y-%m-%d %H:%M:%S",
          tz = "UTC"
        ),
        stringsAsFactors = FALSE
      )
    )
    dt_grid_index_sptmpl <- data.table::merge.data.table(
      dt_grid_index_keys_sptmpl,
      dt_grid_sites_sp,
      by = "site_id"
    )[, c("site_id", "lon", "lat", "time")]
    chr_parquet <- file.path(
      "output/grid/index",
      paste0("index_", chr_grid_stamp_tmpl[x], ".parquet")
    )
    arrow::write_parquet(dt_grid_index_sptmpl, chr_parquet)
    chr_parquet
  }
)
names(list_grid_index_sptmpl) <- chr_grid_stamp_tmpl

################################################################################
qs2::qs_save(
  list_grid_index_sptmpl,
  snakemake@output[["db_grid_index_sptmpl"]]
)
