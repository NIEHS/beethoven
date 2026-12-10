################################################################################
# Animate hourly ensemble PM2.5 at all grid prediction locations.

################################################################################
# Load libraries and source local functions.
library(ggplot2)
library(gganimate)

################################################################################
# Import configured variables and inputs.
chr_config_dir <- snakemake@params[["chr_config_dir"]]
sf_grid_sites_sp <- qs2::qs_read(snakemake@input[["sf_grid_sites_sp"]])
db_grid_pred_meta_mean_sptmpl <- qs2::qs_read(
  snakemake@input[["db_grid_pred_meta_mean_sptmpl"]]
)
# chr_config_dir <- "input"
# sf_grid_sites_sp <- qs2::qs_read("output/grid/sites/sf_grid_sites_sp.qs")
# db_grid_pred_meta_mean_sptmpl <- qs2::qs_read(
#   "output/grid/pred/meta/mean/db_grid_pred_meta_mean_sptmpl.qs"
# )

################################################################################
# Import CONUS state boundaries and project locations for plotting.
sf_conus <- tigris::states(cb = TRUE, resolution = "500k", year = 2025) |>
  dplyr::filter(
    !NAME %in% c(setdiff(NAME, c(state.name, "District of Columbia"))),
    !NAME %in% c("Alaska", "Hawaii")
  )
sf_grid_sites_sp <- sf::st_transform(sf_grid_sites_sp, "EPSG:5070")
sf_conus <- sf::st_transform(sf_conus, "EPSG:5070")
mat_grid_sites_xy_sp <- sf::st_coordinates(sf_grid_sites_sp)
df_grid_plot_sites_sp <- data.frame(
  site_id = sf_grid_sites_sp$site_id,
  x = mat_grid_sites_xy_sp[, "X"],
  y = mat_grid_sites_xy_sp[, "Y"]
)
num_grid_extent <- sf::st_bbox(sf_conus)

################################################################################
# Plot settings.
chr_meta_names <- grep(
  "^meta_[0-9]+$",
  arrow::open_dataset(db_grid_pred_meta_mean_sptmpl)$schema$names,
  value = TRUE
)
stopifnot(length(chr_meta_names) > 0L)

################################################################################
# Calculate hourly ensemble means in SedonaDB before collecting plotting data.
# Restrict the animation to August 2018, during the California wildfire period.
# Average meta learners within each site-hour without averaging across hours.
# An hour is shown in grey unless every meta learner has a finite prediction.
sedonadb::sd_read_parquet(db_grid_pred_meta_mean_sptmpl) |>
  sedonadb::sd_to_view("plot_grid_meta", overwrite = TRUE)
df_grid_pred_meta_hourly_sptmpl <- sedonadb::sd_sql(paste0(
  "SELECT site_id, time AS hour, CASE WHEN ",
  paste(
    sprintf(
      "NOT isnan(%1$s) AND ABS(%1$s) < CAST('Infinity' AS DOUBLE)",
      chr_meta_names
    ),
    collapse = " AND "
  ),
  " THEN (",
  paste(chr_meta_names, collapse = " + "),
  ") / ",
  length(chr_meta_names),
  " END AS mean ",
  "FROM plot_grid_meta ",
  "WHERE time >= TIMESTAMP '2018-08-01 00:00:00' ",
  "AND time < TIMESTAMP '2018-09-01 00:00:00' ",
  "ORDER BY hour, site_id"
)) |>
  sedonadb::sd_collect() |>
  dplyr::left_join(df_grid_plot_sites_sp, by = "site_id")

################################################################################
# Keep a fixed colour scale and retain every UTC hour in chronological order.
# Use coordinate columns rather than repeating sf geometry across all hours.
num_grid_plot_limits <- range(
  df_grid_pred_meta_hourly_sptmpl$mean,
  na.rm = TRUE
)
stopifnot(all(is.finite(num_grid_plot_limits)))
if (diff(num_grid_plot_limits) == 0) {
  num_grid_plot_limits <- num_grid_plot_limits + c(-0.5, 0.5)
}
chr_grid_hours <- format(
  seq(
    as.POSIXct("2018-08-01 00:00:00", tz = "UTC"),
    as.POSIXct("2018-08-31 23:00:00", tz = "UTC"),
    by = "hour"
  ),
  format = "%Y-%m-%d %H:%M",
  tz = "UTC"
)
df_grid_pred_meta_hourly_sptmpl$hour <- factor(
  format(
    as.POSIXct(df_grid_pred_meta_hourly_sptmpl$hour, tz = "UTC"),
    format = "%Y-%m-%d %H:%M",
    tz = "UTC"
  ),
  levels = chr_grid_hours
)

################################################################################
# Draw all sites in grey beneath each hour's values so missing data remain visible.
plot_grid_meta_hourly <- ggplot2::ggplot(df_grid_pred_meta_hourly_sptmpl) +
  ggplot2::geom_point(
    data = df_grid_plot_sites_sp,
    ggplot2::aes(x = x, y = y),
    colour = "grey85",
    shape = 16,
    size = 0.45
  ) +
  ggplot2::geom_point(
    ggplot2::aes(x = x, y = y, colour = mean),
    shape = 16,
    size = 0.45
  ) +
  ggplot2::geom_sf(
    data = sf_conus,
    fill = NA,
    colour = "black"
  ) +
  ggplot2::scale_colour_viridis_c(
    option = "turbo",
    limits = num_grid_plot_limits,
    na.value = "grey85",
    name = expression(PM[2.5] ~ (mu * g / m^3))
  ) +
  ggplot2::coord_sf(
    crs = sf::st_crs(5070),
    default_crs = sf::st_crs(5070),
    datum = NA,
    xlim = num_grid_extent[c("xmin", "xmax")],
    ylim = num_grid_extent[c("ymin", "ymax")]
  ) +
  ggplot2::labs(
    title = "Hourly ensemble PM2.5",
    subtitle = "{current_frame} UTC",
    caption = paste(
      "Hourly mean across meta learners;",
      "missing sites shown in grey."
    )
  ) +
  ggplot2::theme_void() +
  ggplot2::theme(plot.title = ggplot2::element_text(face = "bold")) +
  gganimate::transition_manual(hour)

################################################################################
# Render one frame per hour and save a high-resolution looping GIF.
gganimate::animate(
  plot_grid_meta_hourly,
  nframes = length(chr_grid_hours),
  fps = 20L,
  width = 800L,
  height = 500L,
  device = "ragg_png",
  res = 80,
  bg = "white",
  renderer = gganimate::gifski_renderer(
    file = snakemake@output[["gg_grid_meta_hourly"]],
    # file = "../test/gg_grid_meta_hourly.gif",
    loop = TRUE
  )
)
