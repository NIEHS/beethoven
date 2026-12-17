################################################################################
# Plot meta predictions against observed PM2.5 at withheld sites.

################################################################################
# Load libraries and source local functions.
library(ggplot2)

################################################################################
# Import configured variables and inputs.
list_meta_xgb_model <- qs2::qs_read(snakemake@input[["list_meta_xgb_model"]])
db_test_feat_split_sptmpl <- qs2::qs_read(
  snakemake@input[["db_test_feat_split_sptmpl"]]
)
db_test_pred_meta_mean_sptmpl <- qs2::qs_read(
  snakemake@input[["db_test_pred_meta_mean_sptmpl"]]
)
dt_test_eval_meta <- qs2::qs_read(snakemake@input[["dt_test_eval_meta"]])

################################################################################
# Plot settings.
chr_meta_names <- unique(list_meta_xgb_model$index$prediction)
int_plot_stride <- 97L
int_plot_n <- 5000L
int_plot_nn <- 30L

################################################################################
# Match withheld predictions to observations without collecting all covariates.
# Test prediction files contain no outcome; join by site/time in SedonaDB.
sedonadb::sd_read_parquet(db_test_feat_split_sptmpl) |>
  sedonadb::sd_select(tidyselect::all_of(c(
    "site_id",
    "time",
    list_meta_xgb_model$yvar
  ))) |>
  sedonadb::sd_to_view("plot_test_observations", overwrite = TRUE)
sedonadb::sd_read_parquet(db_test_pred_meta_mean_sptmpl) |>
  sedonadb::sd_select(tidyselect::all_of(c(
    "site_id",
    "time",
    chr_meta_names
  ))) |>
  sedonadb::sd_to_view("plot_test_predictions", overwrite = TRUE)
chr_test_yvar_sql <- paste0(
  '"',
  gsub('"', '""', list_meta_xgb_model$yvar, fixed = TRUE),
  '"'
)
sedonadb::sd_sql(paste0(
  "SELECT pred.site_id, pred.time, obs.",
  chr_test_yvar_sql,
  " AS actual, ",
  paste(paste0("pred.", chr_meta_names), collapse = ", "),
  " FROM plot_test_predictions AS pred ",
  "INNER JOIN plot_test_observations AS obs ",
  "ON pred.site_id = obs.site_id AND pred.time = obs.time"
)) |>
  sedonadb::sd_to_view("plot_test_meta", overwrite = TRUE)

################################################################################
# Use the full withheld-set metrics already calculated by d05_eval.R.
df_test_meta_eval <- as.data.frame(
  dt_test_eval_meta[match(chr_meta_names, dt_test_eval_meta$learner), ]
)

################################################################################
# Use the same reproducible site-hour sample for all learner scatter panels.
# First select every 97th hour across the full period, with a different
# offset per site; then randomly sample up to int_plot_n rows for plotting.
# Spark Parquet timestamps use microseconds; 3,600,000,000 converts to hours.
# This limits plotting/nearest-neighbour work.
# The saved metrics use all valid withheld site-hour pairs.
chr_test_sample_sql <- paste0(
  "SELECT site_id, time, actual, ",
  paste(chr_meta_names, collapse = ", "),
  " FROM plot_test_meta WHERE ",
  "(CAST(site_id AS BIGINT) + ",
  "CAST(CAST(time AS BIGINT) / 3600000000 AS BIGINT)) % ",
  int_plot_stride,
  " = 0 ORDER BY time, site_id"
)
df_test_pred_meta_mean_sample_sptmpl <- sedonadb::sd_sql(
  chr_test_sample_sql
) |>
  sedonadb::sd_collect()
set.seed(20261117)
df_test_pred_meta_mean_sample_sptmpl <- df_test_pred_meta_mean_sample_sptmpl |>
  dplyr::slice_sample(
    n = min(int_plot_n, nrow(df_test_pred_meta_mean_sample_sptmpl))
  ) |>
  dplyr::arrange(time, site_id)

################################################################################
# Two-dimensional k-nearest-neighbour density in observed/predicted coordinates.
# Both axes use ug/m3. Density is calculated separately within each learner.
df_test_pred_meta_density_sptmpl <- dplyr::bind_rows(lapply(
  chr_meta_names,
  function(x) {
    df_x <- df_test_pred_meta_mean_sample_sptmpl |>
      dplyr::transmute(
        site_id,
        time,
        actual,
        prediction = .data[[x]],
        learner = x
      ) |>
      dplyr::filter(is.finite(actual), is.finite(prediction))
    int_nn <- min(int_plot_nn, nrow(df_x) - 1L)
    if (int_nn < 1L) {
      df_x$density <- rep(1, nrow(df_x))
      return(df_x)
    }
    num_nn_radius <- FNN::get.knn(
      as.matrix(df_x[, c("actual", "prediction")]),
      k = int_nn
    )$nn.dist[, int_nn]
    # A positive distance floor keeps coincident pairs' density finite.
    df_x$density <- int_nn /
      (nrow(df_x) * pi * pmax(num_nn_radius, sqrt(.Machine$double.eps))^2)
    df_x
  }
)) |>
  dplyr::arrange(time, site_id, learner)
chr_meta_labels <- stats::setNames(
  sprintf(
    "%s\nRMSE %.2f | MAE %.2f",
    gsub("meta_", "Meta: ", df_test_meta_eval$learner),
    df_test_meta_eval$rmse,
    df_test_meta_eval$mae
  ),
  df_test_meta_eval$learner
)
num_test_plot_limits <- range(
  df_test_pred_meta_density_sptmpl$actual,
  df_test_pred_meta_density_sptmpl$prediction
)

################################################################################
plot_test_meta_mean_observed <- ggplot2::ggplot(
  df_test_pred_meta_density_sptmpl,
  ggplot2::aes(x = actual, y = prediction, colour = density)
) +
  ggplot2::geom_point(size = 0.25, alpha = 0.7) +
  ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  ggplot2::facet_wrap(
    ggplot2::vars(learner),
    nrow = 5,
    ncol = 2,
    labeller = ggplot2::labeller(learner = chr_meta_labels)
  ) +
  ggplot2::scale_colour_viridis_c(
    option = "turbo",
    transform = "log10",
    name = "NN density"
  ) +
  ggplot2::coord_equal(
    xlim = num_test_plot_limits,
    ylim = num_test_plot_limits
  ) +
  ggplot2::labs(
    title = "Withheld-site meta predictions versus observed PM2.5",
    x = expression(Observed ~ PM[2.5] ~ (mu * g / m^3)),
    y = expression(Predicted ~ PM[2.5] ~ (mu * g / m^3)),
    caption = sprintf(
      paste0(
        "Points: up to %s sampled site-hours per learner.\n",
        "Metrics: all valid withheld-site pairs.\n"
      ),
      format(nrow(df_test_pred_meta_mean_sample_sptmpl), big.mark = ",")
    )
  ) +
  ggplot2::theme_minimal() +
  ggplot2::theme(strip.text = ggplot2::element_text(size = 8))
ggplot2::ggsave(
  filename = snakemake@output[["gg_test_meta_mean_observed"]],
  plot = plot_test_meta_mean_observed,
  device = ragg::agg_png,
  width = 12,
  height = 15,
  units = "in",
  dpi = 150,
  bg = "white"
)
