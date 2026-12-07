################################################################################
# Map time-averaged grid predictions for the ensemble and each meta learner.

################################################################################
# Load libraries and source local functions.
library(ggplot2)
library(grDevices)

################################################################################
# Import configured variables and inputs.
sf_grid_sites_sp <- qs2::qs_read(snakemake@input[["sf_grid_sites_sp"]])
db_grid_pred_meta_mean_sptmpl <- qs2::qs_read(
  snakemake@input[["db_grid_pred_meta_mean_sptmpl"]]
)

################################################################################
# Import state boundaries.
sf_conus <- tigris::states(cb = TRUE, resolution = "500k", year = 2025) |>
  dplyr::filter(
    !NAME %in% c(setdiff(NAME, c(state.name, "District of Columbia"))),
    !NAME %in% c("Alaska", "Hawaii")
  )

################################################################################
# Transform to North America-centric projection for plots.
sf_grid_sites_sp <- sf::st_transform(
  sf::st_as_sf(sf_grid_sites_sp),
  "EPSG:5070"
)
sf_conus <- sf::st_transform(sf_conus, "EPSG:5070")
stopifnot(identical(sf::st_crs(sf_grid_sites_sp), sf::st_crs(sf_conus)))

################################################################################
# Plot settings.
chr_meta_names <- grep(
  "^meta_[0-9]+$",
  arrow::open_dataset(db_grid_pred_meta_mean_sptmpl)$schema$names,
  value = TRUE
)
chr_map_jet <- grDevices::colorRampPalette(
  c("#000080", "#0000FF", "#00FFFF", "#FFFF00", "#FF0000", "#800000")
)(256)

################################################################################
# 2. Time-averaged grid predictions, aggregated in SedonaDB rather than in R.
# Collect one row per site with each learner's mean across all available hours.
sedonadb::sd_read_parquet(db_grid_pred_meta_mean_sptmpl) |>
  sedonadb::sd_to_view("plot_grid_meta", overwrite = TRUE)
df_grid_pred_meta_mean_sp <- sedonadb::sd_sql(paste0(
  "SELECT site_id, MIN(time) AS time_start, MAX(time) AS time_end, ",
  paste(
    sprintf("AVG(%s) AS %s", chr_meta_names, chr_meta_names),
    collapse = ", "
  ),
  " FROM plot_grid_meta GROUP BY site_id ORDER BY site_id"
)) |>
  sedonadb::sd_collect()
df_grid_pred_meta_mean_sp$mean <- rowMeans(
  df_grid_pred_meta_mean_sp[, chr_meta_names]
)
sf_grid_pred_meta_mean_sp <- sf_grid_sites_sp |>
  dplyr::left_join(df_grid_pred_meta_mean_sp, by = "site_id")
sf_grid_pred_meta_members_sp <- sf_grid_sites_sp |>
  dplyr::left_join(
    df_grid_pred_meta_mean_sp |>
      tidyr::pivot_longer(
        cols = tidyselect::all_of(chr_meta_names),
        names_to = "learner",
        values_to = "prediction"
      ),
    by = "site_id"
  )
chr_grid_period <- sprintf(
  "%s to %s UTC",
  format(min(df_grid_pred_meta_mean_sp$time_start), "%Y-%m-%d", tz = "UTC"),
  format(max(df_grid_pred_meta_mean_sp$time_end), "%Y-%m-%d", tz = "UTC")
)
num_grid_plot_limits <- range(
  as.matrix(df_grid_pred_meta_mean_sp[, chr_meta_names]),
  na.rm = TRUE
)

################################################################################
# Choose three reproducible random cells with predictions; label them on the map.
set.seed(20261117)
df_grid_plot_sites_sp <- data.frame(
  site_id = sample(df_grid_pred_meta_mean_sp$site_id, size = 3),
  label = c("A", "B", "C")
)
sf_grid_plot_sites_sp <- sf::st_sf(
  df_grid_plot_sites_sp,
  geometry = h3jsr::cell_to_point(df_grid_plot_sites_sp$site_id)
)
sf_grid_plot_sites_sp <- sf::st_transform(sf_grid_plot_sites_sp, "EPSG:5070")

################################################################################
plot_grid_meta_mean <- ggplot2::ggplot(sf_grid_pred_meta_mean_sp) +
  ggplot2::geom_sf(
    ggplot2::aes(fill = mean),
    shape = 21,
    size = 1,
    stroke = 0
  ) +
  ggplot2::geom_sf(
    data = sf_conus,
    fill = NA,
    color = "black"
  ) +
  ggplot2::geom_sf(
    data = sf_grid_plot_sites_sp,
    shape = 21,
    fill = "white",
    size = 5
  ) +
  ggplot2::geom_sf_text(
    data = sf_grid_plot_sites_sp,
    ggplot2::aes(label = label),
    fun.geometry = identity,
    nudge_y = 0.12,
    fontface = "bold",
    size = 4
  ) +
  ggplot2::scale_fill_gradientn(
    colours = chr_map_jet,
    limits = num_grid_plot_limits,
    name = expression(PM[2.5] ~ (mu * g / m^3))
  ) +
  ggplot2::coord_sf(datum = NA) +
  ggplot2::labs(
    title = "Mean Ensemble PM2.5 (all learners, all hours)"
  ) +
  ggplot2::theme_void() +
  ggplot2::theme(plot.title = ggplot2::element_text(face = "bold"))
ggplot2::ggsave(
  filename = snakemake@output[["gg_grid_meta_mean"]],
  plot = plot_grid_meta_mean,
  device = ragg::agg_png,
  width = 12,
  height = 6,
  units = "in",
  dpi = 150,
  bg = "white"
)

################################################################################
plot_grid_meta_members <- ggplot2::ggplot(sf_grid_pred_meta_members_sp) +
  ggplot2::geom_sf(
    ggplot2::aes(fill = prediction),
    shape = 21,
    size = 1,
    stroke = 0
  ) +
  ggplot2::facet_wrap(ggplot2::vars(learner), nrow = 5, ncol = 2) +
  ggplot2::geom_sf(
    data = sf_conus,
    fill = NA,
    color = "black"
  ) +
  ggplot2::scale_fill_gradientn(
    colours = chr_map_jet,
    limits = num_grid_plot_limits,
    name = expression(PM[2.5] ~ (mu * g / m^3))
  ) +
  ggplot2::coord_sf(datum = NA) +
  ggplot2::labs(
    title = "Mean PM2.5 by learner (all hours)"
  ) +
  ggplot2::theme_void() +
  ggplot2::theme(strip.text = ggplot2::element_text(face = "bold"))
ggplot2::ggsave(
  filename = snakemake@output[["gg_grid_meta_members"]],
  plot = plot_grid_meta_members,
  device = ragg::agg_png,
  width = 12,
  height = 12,
  units = "in",
  dpi = 150,
  bg = "white"
)
