################################################################################
# Create temporary Parquet fixtures for commit and manifest tests.
# ------------------------------------------------------------------------------
# Define the site, time, and variable request shared by these tests.
fn_record_request <- function(
  vec_time = 2018:2019,
  int_sites = 2L,
  chr_variables = "value"
) {
  list(
    source = "fixture",
    sites = data.frame(
      site_id = sprintf("site_%02d", seq_len(int_sites)),
      longitude = seq(-100, -99, length.out = int_sites),
      latitude = 40
    ),
    time = vec_time,
    variables = chr_variables,
    settings = list(version = "1", crs = "EPSG:4326")
  )
}
# ------------------------------------------------------------------------------
# Write complete site-period rows for each requested temporal resolution.
fn_record_write <- function(list_request, chr_path) {
  list_request <- beethoven:::plan_normalize(list_request)$request
  int_periods <- if (is.null(list_request$time)) {
    1L
  } else {
    length(list_request$time)
  }
  df_data <- data.frame(
    site_id = rep(list_request$sites$site_id, times = int_periods),
    value = 1
  )
  if (!is.null(list_request$time)) {
    chr_key <- switch(
      list_request$resolution,
      annual = "year",
      daily = "date",
      hourly = "time"
    )
    df_data[[chr_key]] <- rep(
      list_request$time, each = nrow(list_request$sites)
    )
  }
  arrow::write_parquet(df_data, chr_path)
  invisible(chr_path)
}
