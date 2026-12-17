################################################################################
# Map AQS sites used for model development.

################################################################################
# Load libraries.
library(ggplot2)
library(sf)

################################################################################
# Import configured variables and inputs.
sf_train_sites_sp <- qs2::qs_read(snakemake@input[["sf_train_sites_sp"]])
db_train_feat_merge_sptmpl <- qs2::qs_read(snakemake@input[[
  "db_train_feat_merge_sptmpl"
]])

################################################################################
# Count unique site-hours from the full merged data before the site split.
# Retain hours with missing covariates, which are imputed downstream.
sedonadb::sd_read_parquet(db_train_feat_merge_sptmpl) |>
  sedonadb::sd_to_view("plot_train_site_hours", overwrite = TRUE)
df_train_sites_hours_sp <- sedonadb::sd_sql(paste0(
  "SELECT site_id, COUNT(DISTINCT time) AS site_hours ",
  "FROM plot_train_site_hours ",
  "WHERE site_id IS NOT NULL AND time IS NOT NULL ",
  "GROUP BY site_id ORDER BY site_id"
)) |>
  sedonadb::sd_collect()
sf_train_sites_hours_sp <- sf_train_sites_sp |>
  dplyr::left_join(df_train_sites_hours_sp, by = "site_id") |>
  dplyr::mutate(site_hours = dplyr::coalesce(.data$site_hours, 0)) |>
  dplyr::arrange(.data$site_hours)

################################################################################
# Import state boundaries.
sf_conus <- tigris::states(cb = TRUE, resolution = "500k", year = 2025) |>
  dplyr::filter(
    .data$NAME %in%
      c(
        setdiff(state.name, c("Alaska", "Hawaii")),
        "District of Columbia"
      )
  )

################################################################################
# Transform to North America-centric projection for plots.
sf_train_sites_hours_sp <- sf::st_transform(
  sf_train_sites_hours_sp,
  "EPSG:5070"
)
sf_conus <- sf::st_transform(sf_conus, "EPSG:5070")
stopifnot(identical(sf::st_crs(sf_train_sites_hours_sp), sf::st_crs(sf_conus)))

################################################################################
# Map monitoring coverage with one point per site.
plot_train_sites_hours_sp <- ggplot2::ggplot() +
  ggplot2::geom_sf(
    data = sf_conus,
    fill = "grey97",
    colour = "grey65",
    linewidth = 0.25
  ) +
  ggplot2::geom_sf(
    data = sf_train_sites_hours_sp,
    ggplot2::aes(fill = .data$site_hours),
    shape = 21,
    size = 2,
    colour = "grey20",
    stroke = 0.15
  ) +
  ggplot2::scale_fill_viridis_c(
    name = "Site-hours",
    labels = scales::label_comma()
  ) +
  ggplot2::coord_sf(datum = NA) +
  ggplot2::labs(
    title = "AQS site contributions to the modeling dataset",
    subtitle = sprintf(
      "%s sites | %s distinct site-hours",
      format(nrow(sf_train_sites_hours_sp), big.mark = ",", trim = TRUE),
      format(
        sum(sf_train_sites_hours_sp$site_hours),
        big.mark = ",",
        trim = TRUE,
        scientific = FALSE
      )
    ),
    caption = "Full merged covariate dataset, before the training/test split."
  ) +
  ggplot2::theme_void() +
  ggplot2::theme(
    plot.title = ggplot2::element_text(face = "bold"),
    legend.position = "right"
  )

################################################################################
# Save the map to its declared output.
dir.create(
  dirname(snakemake@output[["gg_train_sites_hours_sp"]]),
  recursive = TRUE,
  showWarnings = FALSE
)
ggplot2::ggsave(
  filename = snakemake@output[["gg_train_sites_hours_sp"]],
  plot = plot_train_sites_hours_sp,
  device = ragg::agg_png,
  width = 12,
  height = 7,
  units = "in",
  dpi = 150,
  bg = "white"
)
