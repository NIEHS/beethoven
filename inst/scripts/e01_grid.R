################################################################################
# Process Uber H3 hexagon grid locations as an {sf} object.

################################################################################
# Load libraries and source local functions.
library(h3jsr)

################################################################################
# Import configured variables and inputs.
int_grid_res <- snakemake@params[["int_grid_res"]]
list_init_index_tmpl <- qs2::qs_read(snakemake@input[["list_init_index_tmpl"]])
chr_init_stamp_tmpl <- qs2::qs_read(snakemake@input[["chr_init_stamp_tmpl"]])
list_meta_xgb_model <- qs2::qs_read(snakemake@input[["list_meta_xgb_model"]])

################################################################################
# Import fixture boundary.
sf_nc <- sf::st_read(system.file("shape/nc.shp", package = "sf"))[, "NAME"]

################################################################################
# Union boundaries.
sf_geometry <- sf::st_sf(
  geometry = sf::st_union(
    sf::st_geometry(
      sf::st_make_valid(
        sf::st_transform(sf_nc, "EPSG:4326")
      )
    )
  )
)

################################################################################
# Generate H3 grid from unioned boundary.
chr_grid_sites_id <- unique(
  unlist(
    h3jsr::polygon_to_cells(sf_geometry, res = int_grid_res),
    use.names = FALSE
  )
)
chr_grid_sites_id <- chr_grid_sites_id[!is.na(chr_grid_sites_id)]

################################################################################
# Convert H3 grid to `sf` points (hexagon centroids).
sf_grid_sites_sp <- sf::st_sf(
  site_id = chr_grid_sites_id,
  geometry = h3jsr::cell_to_point(chr_grid_sites_id)
)

################################################################################
# Sites with latitude and longitude.
df_grid_sites_sp <- sf::st_drop_geometry(sf_grid_sites_sp)
mat_grid_sites_xy_sp <- sf::st_coordinates(sf_grid_sites_sp)
df_grid_sites_sp$lon <- mat_grid_sites_xy_sp[, "X"]
df_grid_sites_sp$lat <- mat_grid_sites_xy_sp[, "Y"]
dt_grid_sites_sp <- data.table::data.table(df_grid_sites_sp)

################################################################################
# Expand and write all grid sites within each initialized time batch.
list_grid_index_sptmpl <- lapply(
  seq_along(list_init_index_tmpl),
  function(i) {
    message("Writing grid index batch ", i, "/", length(list_init_index_tmpl))
    dt_grid_index_keys_sptmpl <- data.table::data.table(
      expand.grid(
        site_id = dt_grid_sites_sp$site_id,
        time = as.POSIXct(
          list_init_index_tmpl[[i]],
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
      paste0("index_", chr_init_stamp_tmpl[i], ".parquet")
    )
    arrow::write_parquet(dt_grid_index_sptmpl, chr_parquet)
    chr_parquet
  }
)
names(list_grid_index_sptmpl) <- chr_init_stamp_tmpl

################################################################################
qs2::qs_save(sf_grid_sites_sp, snakemake@output[["sf_grid_sites_sp"]])
qs2::qs_save(
  list_grid_index_sptmpl,
  snakemake@output[["db_grid_index_sptmpl"]]
)
