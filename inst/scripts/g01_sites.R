################################################################################
# Map AQS sites used for model development.

################################################################################
# Load libraries.
library(ggplot2)
library(sf)

################################################################################
# Import configured variables and inputs.
sf_train_sites_sp <- qs2::qs_read(snakemake@input[["sf_train_sites_sp"]])
sf_train_sites_split_sp <- qs2::qs_read(snakemake@input[[
  "sf_train_sites_split_sp"
]])
sf_test_sites_split_sp <- qs2::qs_read(snakemake@input[[
  "sf_test_sites_split_sp"
]])
db_train_feat_merge_sptmpl <- qs2::qs_read(snakemake@input[[
  "db_train_feat_merge_sptmpl"
]])
list_outer_cv_idx <- qs2::qs_read(snakemake@input[["list_outer_cv_idx"]])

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
    colour = "black",
    fill = "white",
    linewidth = 0.25
  ) +
  ggplot2::geom_sf(
    data = sf_train_sites_hours_sp,
    ggplot2::aes(
      fill = .data$site_hours,
      shape = "U.S. EPA AQS monitor location"
    ),
    size = 2,
    colour = "grey20",
    stroke = 0.15,
    show.legend = "point"
  ) +
  ggplot2::scale_shape_manual(
    name = NULL,
    values = 21,
    guide = ggplot2::guide_legend(
      order = 1,
      override.aes = list(fill = "grey60", size = 3)
    )
  ) +
  ggplot2::scale_fill_viridis_c(
    name = "Site-hours",
    labels = scales::label_comma(),
    guide = ggplot2::guide_colourbar(order = 2)
  ) +
  ggplot2::coord_sf(datum = NA) +
  ggplot2::theme_void() +
  ggplot2::theme(
    plot.title = ggplot2::element_text(face = "bold"),
    legend.position = "right"
  )

################################################################################
# Combine the site sets, drawing test sites after training sites.
sf_sites_split_sp <- dplyr::bind_rows(
  dplyr::mutate(sf_train_sites_split_sp, partition = "Training"),
  dplyr::mutate(sf_test_sites_split_sp, partition = "Test")
) |>
  sf::st_transform(crs = 5070L)

################################################################################
# Map training and test sites with state boundaries and a shared legend.
plot_train_sites_split_sp <- ggplot2::ggplot() +
  ggplot2::geom_sf(
    data = sf_conus,
    fill = "white",
    colour = "black",
    linewidth = 0.25
  ) +
  ggplot2::geom_sf(
    data = sf_sites_split_sp,
    ggplot2::aes(colour = .data$partition, shape = .data$partition),
    size = 1.5,
    alpha = 0.8
  ) +
  ggplot2::scale_colour_manual(
    name = "AQS sites",
    values = c(Training = "#0072B2", Test = "#D55E00"),
    breaks = c("Training", "Test")
  ) +
  ggplot2::scale_shape_manual(
    name = "U.S. EPA AQS monitor location",
    values = c(Training = 16L, Test = 17L),
    breaks = c("Training", "Test")
  ) +
  ggplot2::coord_sf(
    crs = sf::st_crs(sf_conus),
    xlim = sf::st_bbox(sf_conus)[c("xmin", "xmax")],
    ylim = sf::st_bbox(sf_conus)[c("ymin", "ymax")],
    datum = NA,
    expand = FALSE
  ) +
  ggplot2::theme_void() +
  ggplot2::theme(legend.position = "right")

################################################################################
# Combine analysis and assessment sites for each saved outer fold.
sf_train_sites_5070_sp <- sf::st_transform(
  sf_train_sites_split_sp,
  crs = sf::st_crs(sf_conus)
)
sf_train_sites_outer_cv_sp <- dplyr::bind_rows(lapply(
  names(list_outer_cv_idx),
  function(x) {
    list_outer_fold <- list_outer_cv_idx[[x]]
    dplyr::bind_rows(
      sf_train_sites_5070_sp |>
        dplyr::filter(.data$site_id %in% list_outer_fold$analysis) |>
        dplyr::mutate(partition = "Analysis"),
      sf_train_sites_5070_sp |>
        dplyr::filter(.data$site_id %in% list_outer_fold$assessment) |>
        dplyr::mutate(partition = "Assessment")
    ) |>
      dplyr::mutate(fold = x)
  }
))

################################################################################
# Label each outer fold with its analysis and assessment site counts.
chr_outer_labels <- stats::setNames(
  vapply(
    names(list_outer_cv_idx),
    function(x) {
      sprintf(
        "%s\nAnalysis: %s | Assessment: %s",
        x,
        length(list_outer_cv_idx[[x]]$analysis),
        length(list_outer_cv_idx[[x]]$assessment)
      )
    },
    character(1L)
  ),
  names(list_outer_cv_idx)
)

################################################################################
# Map the saved outer folds with a shared legend and state boundaries.
plot_train_sites_outer_cv_sp <- ggplot2::ggplot() +
  ggplot2::geom_sf(
    data = sf_conus,
    fill = "grey98",
    colour = "grey70",
    linewidth = 0.2
  ) +
  ggplot2::geom_sf(
    data = sf_train_sites_outer_cv_sp,
    ggplot2::aes(colour = .data$partition, shape = .data$partition),
    size = 1.2,
    alpha = 0.8
  ) +
  ggplot2::facet_wrap(
    ggplot2::vars(fold),
    ncol = 1L,
    labeller = ggplot2::labeller(fold = chr_outer_labels)
  ) +
  ggplot2::scale_colour_manual(
    name = "AQS site role",
    values = c(Analysis = "#0072B2", Assessment = "#D55E00"),
    breaks = c("Analysis", "Assessment")
  ) +
  ggplot2::scale_shape_manual(
    name = "AQS site role",
    values = c(Analysis = 16L, Assessment = 17L),
    breaks = c("Analysis", "Assessment")
  ) +
  ggplot2::coord_sf(
    crs = sf::st_crs(sf_conus),
    xlim = sf::st_bbox(sf_conus)[c("xmin", "xmax")],
    ylim = sf::st_bbox(sf_conus)[c("ymin", "ymax")],
    datum = NA,
    expand = FALSE
  ) +
  ggplot2::labs(
    title = "Outer spatial cross-validation folds",
    subtitle = "Retained training sites; each site is assessed in one fold"
  ) +
  ggplot2::theme_void() +
  ggplot2::theme(
    legend.position = "bottom",
    strip.text = ggplot2::element_text(size = 10),
    plot.title = ggplot2::element_text(face = "bold")
  )

################################################################################
# Save the maps to their declared outputs.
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
dir.create(
  dirname(snakemake@output[["gg_train_sites_outer_cv_sp"]]),
  recursive = TRUE,
  showWarnings = FALSE
)
ggplot2::ggsave(
  filename = snakemake@output[["gg_train_sites_outer_cv_sp"]],
  plot = plot_train_sites_outer_cv_sp,
  device = ragg::agg_png,
  width = 12,
  height = 5 * length(list_outer_cv_idx),
  units = "in",
  dpi = 150,
  bg = "white"
)
dir.create(
  dirname(snakemake@output[["gg_train_sites_split_sp"]]),
  recursive = TRUE,
  showWarnings = FALSE
)
ggplot2::ggsave(
  filename = snakemake@output[["gg_train_sites_split_sp"]],
  plot = plot_train_sites_split_sp,
  device = ragg::agg_png,
  width = 12,
  height = 7,
  units = "in",
  dpi = 150,
  bg = "white"
)
