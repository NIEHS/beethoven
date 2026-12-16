################################################################################
# Generate reusable inputs for Spark assembly, fitting, and prediction tests.
# Run from the package root with: Rscript tests/testdata/generate.R
# Requires DBI and duckdb. No Spark session or model fitting is performed.
#
# Layout:
#   shared/df_spark_sptmpl.rds      Canonical 100-site, 24-hour data.frame.
#   fit/parquet/part-*.parquet      Same data in four shuffled six-hour parts.
#   fit/list_cv_idx.rds             Two spatial partitions, five folds each.
#   fit/df_params.rds               One small parameter set per partition.
#   fit/list_fit_args.rds           xvar, yvar, dvar, and stage arguments.
#   fit/failures/*.parquet          Invalid schemas, values, and truncated data.
#   assemble/df_edge_cases.rds      Zeros, negative values, NA, and NaN.
#   assemble/df_unlabeled.rds       Edge cases without the response column.
#   assemble/df_missing_lon.rds     Edge cases without the longitude column.
#   assemble/list_assemble_args.rds Predictor names, response, and row limit.
#   predict/grid-ordered.parquet    Unlabeled grid in canonical feature/key
#                                   order.
#   predict/grid-reordered.parquet  Same grid with reordered features and rows.
#   predict/df_grid.rds             Expected grid identifiers, sorted by key.
#
# Read R objects with readRDS(). Point fit_xgb_spark(input = ...) at
# fit/parquet/. Register assembler data.frames in Spark before calling
# assemble_xgb_features().
# Coordinates are identifiers here: dvar excludes lon/lat from predictors so
# the feature vector contains exactly temp, humid, and smoke in that order.
# Pass yvar = NULL to assemble the same predictors without a response label.
# Generate .ubj models and prediction outputs in temporary directories during
# live integration runs; they are not fixtures.

################################################################################
stopifnot(
  requireNamespace("DBI", quietly = TRUE),
  requireNamespace("duckdb", quietly = TRUE)
)

fixture_dir <- file.path("tests", "testdata")
stopifnot(file.exists(file.path(fixture_dir, "generate.R")))
for (directory in c(
  "shared",
  "fit/parquet",
  "fit/failures",
  "assemble",
  "predict"
)) {
  dir.create(
    file.path(fixture_dir, directory),
    recursive = TRUE,
    showWarnings = FALSE
  )
}

RNGkind("Mersenne-Twister", "Inversion", "Rejection")
set.seed(20261204L)

################################################################################
# Random locations in a North Carolina bounding box. Site coordinates remain
# fixed for all hours; the measurements and covariates vary by site and hour.
n_sites <- 100L
n_hours <- 24L
df_sites <- data.frame(
  site_id = sprintf("site_%03d", seq_len(n_sites)),
  lon = runif(n_sites, min = -84, max = -76),
  lat = runif(n_sites, min = 34, max = 36.5)
)
hours <- seq(
  as.POSIXct("2024-01-01 00:00:00", tz = "UTC"),
  by = "hour",
  length.out = n_hours
)
# Keep POSIXct storage double: some database readers misinterpret integer-backed
# timestamps returned by seq() for this whole-second range.
storage.mode(hours) <- "double"
site_index <- rep(seq_len(n_sites), each = n_hours)
n_rows <- n_sites * n_hours

# temp is in degrees Celsius, humid is relative humidity (%), and smoke is
# an integer 0/1 indicator. A noisy response retains a simple learnable signal.
temp <- round(rnorm(n_rows, mean = 20, sd = 8), 3)
humid <- round(runif(n_rows, min = 20, max = 95), 3)
smoke <- as.integer(rbinom(n_rows, size = 1L, prob = 0.25))
response <- round(
  pmax(
    0,
    3 + 0.25 * temp + 0.05 * humid + 10 * smoke + rnorm(n_rows, sd = 2)
  ),
  3
)

df_spark_sptmpl <- data.frame(
  site_id = df_sites$site_id[site_index],
  time = rep(hours, times = n_sites),
  lon = df_sites$lon[site_index],
  lat = df_sites$lat[site_index],
  Sample_Measurement = response,
  temp = temp,
  humid = humid,
  smoke = smoke
)
saveRDS(
  df_spark_sptmpl,
  file.path(fixture_dir, "shared", "df_spark_sptmpl.rds"),
  compress = "xz",
  version = 3
)

################################################################################
# Four six-hour Parquet parts, each with 600 rows and the same typed schema.
# Shuffle within each part so consumers must align observations by keys.
# DuckDB writes UTC microsecond timestamps and files readable by older Arrow
# versions as well as Spark, without relying on the local Arrow writer.
write_parquet_fixture <- function(data, path) {
  con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  # Explicit epoch conversion preserves the UTC timezone in Parquet metadata.
  data$time <- as.numeric(data$time)
  DBI::dbWriteTable(con, "fixture", data)
  DBI::dbExecute(
    con,
    paste(
      "COPY (SELECT * REPLACE (to_timestamp(time) AS time) FROM fixture) TO",
      DBI::dbQuoteString(con, path),
      "(FORMAT PARQUET, COMPRESSION SNAPPY)"
    )
  )
  invisible(path)
}

part <- rep(rep(seq_len(4L), each = 6L), times = n_sites)
for (i in seq_len(4L)) {
  rows <- which(part == i)
  write_parquet_fixture(
    df_spark_sptmpl[sample(rows), ],
    file.path(fixture_dir, "fit", "parquet", sprintf("part-%03d.parquet", i))
  )
}

################################################################################
# Malformed fitting inputs are written once and reused by failure tests.
# Missing paths and empty directories are created only as temporary test state.
writeBin(
  readBin(
    file.path(fixture_dir, "fit", "parquet", "part-001.parquet"),
    what = "raw",
    n = 64L
  ),
  file.path(fixture_dir, "fit", "failures", "truncated.parquet")
)
df_string_temp <- df_spark_sptmpl
df_string_temp$temp <- as.character(df_string_temp$temp)
write_parquet_fixture(
  df_string_temp,
  file.path(fixture_dir, "fit", "failures", "string-temperature.parquet")
)
write_parquet_fixture(
  df_spark_sptmpl[setdiff(names(df_spark_sptmpl), "site_id")],
  file.path(fixture_dir, "fit", "failures", "missing-site.parquet")
)
write_parquet_fixture(
  df_spark_sptmpl[setdiff(names(df_spark_sptmpl), "Sample_Measurement")],
  file.path(fixture_dir, "fit", "failures", "missing-response.parquet")
)
write_parquet_fixture(
  df_spark_sptmpl[FALSE, ],
  file.path(fixture_dir, "fit", "failures", "empty-data.parquet")
)
df_missing_site_values <- df_spark_sptmpl
df_missing_site_values$site_id <- NA_character_
write_parquet_fixture(
  df_missing_site_values,
  file.path(fixture_dir, "fit", "failures", "missing-site-values.parquet")
)
df_infinite_response <- df_spark_sptmpl
df_infinite_response$Sample_Measurement <- Inf
write_parquet_fixture(
  df_infinite_response,
  file.path(fixture_dir, "fit", "failures", "infinite-response.parquet")
)

################################################################################
# Prediction inputs use new site IDs and omit the response. Keep both column
# and row orders so tests can check feature order and key alignment together.
df_grid <- df_spark_sptmpl[c(
  "site_id",
  "time",
  "lon",
  "lat",
  "temp",
  "humid",
  "smoke"
)]
df_grid$site_id <- paste0("grid_", df_grid$site_id)
df_grid <- df_grid[order(df_grid$site_id, df_grid$time), ]
write_parquet_fixture(
  df_grid,
  file.path(fixture_dir, "predict", "grid-ordered.parquet")
)
write_parquet_fixture(
  df_grid[
    order(df_grid$time, df_grid$site_id, decreasing = TRUE),
    c("site_id", "time", "lon", "lat", "smoke", "humid", "temp")
  ],
  file.path(fixture_dir, "predict", "grid-reordered.parquet")
)
saveRDS(
  df_grid[c("site_id", "time", "lon", "lat")],
  file.path(fixture_dir, "predict", "df_grid.rds"),
  compress = "xz",
  version = 3
)

################################################################################
# Two deterministic spatial partitions: west-to-east and south-to-north.
# Each partition has five contiguous coordinate-ordered groups of 20 sites.
# Every site is assessed once per partition; all 24 hours stay with its site.
# These are unbuffered spatial folds over spatiotemporal observations. The
# fitting API splits by site ID, so time-only holdouts cannot be encoded here.
site_orders <- list(
  df_sites$site_id[order(df_sites$lon, df_sites$lat)],
  df_sites$site_id[order(df_sites$lat, df_sites$lon)]
)
list_cv_idx <- lapply(site_orders, function(site_order) {
  assessment_groups <- split(site_order, rep(seq_len(5L), each = 20L))
  folds <- lapply(assessment_groups, function(assessment) {
    list(
      analysis = setdiff(df_sites$site_id, assessment),
      assessment = assessment
    )
  })
  names(folds) <- sprintf("fold_%02d", seq_along(folds))
  folds
})
names(list_cv_idx) <- sprintf("repeat_%03d", seq_along(list_cv_idx))
saveRDS(
  list_cv_idx,
  file.path(fixture_dir, "fit", "list_cv_idx.rds"),
  compress = "xz",
  version = 3
)

################################################################################
# Distinct, short fitting configurations. Each row applies to all folds of
# the corresponding entry in list_cv_idx. Full row/column sampling reduces
# unnecessary stochastic variation in integration runs.
df_params <- data.frame(
  num_round = c(2L, 3L),
  max_depth = c(2L, 3L),
  eta = c(0.2, 0.3),
  min_child_weight = c(1, 1),
  subsample = c(1, 1),
  colsample_bytree = c(1, 1),
  lambda = c(1, 1)
)
saveRDS(
  df_params,
  file.path(fixture_dir, "fit", "df_params.rds"),
  compress = "xz",
  version = 3
)

list_fit_args <- list(
  xvar = c("temp", "humid", "smoke"),
  yvar = "Sample_Measurement",
  dvar = c("site_id", "time", "lon", "lat"),
  stage = "base"
)
saveRDS(
  list_fit_args,
  file.path(fixture_dir, "fit", "list_fit_args.rds"),
  compress = "xz",
  version = 3
)

################################################################################
# Small assembler-only variants of the canonical schema. Row keys and response
# values remain valid. The three predictor columns exercise these rows:
# 1: all zeros; 2: zero temperature; 3: negative temperature; 4: zero humidity;
# 5: missing temperature; 6: missing humidity; 7: smoke-only;
# 8: NaN temperature.
# smoke remains integer 0/1 throughout. Keep these separate from clean fit data.
df_edge_cases <- df_spark_sptmpl[seq_len(8L), ]
df_edge_cases$temp <- c(0, 0, -5, 25, NA_real_, 17.5, 0, NaN)
df_edge_cases$humid <- c(0, 50, 80, 0, 60, NA_real_, 0, 40)
df_edge_cases$smoke <- c(0L, 1L, 0L, 1L, 1L, 0L, 1L, 0L)
saveRDS(
  df_edge_cases,
  file.path(fixture_dir, "assemble", "df_edge_cases.rds"),
  compress = "xz",
  version = 3
)
saveRDS(
  df_edge_cases[setdiff(names(df_edge_cases), "Sample_Measurement")],
  file.path(fixture_dir, "assemble", "df_unlabeled.rds"),
  compress = "xz",
  version = 3
)
saveRDS(
  df_edge_cases[setdiff(names(df_edge_cases), "lon")],
  file.path(fixture_dir, "assemble", "df_missing_lon.rds"),
  compress = "xz",
  version = 3
)
saveRDS(
  list(
    chr_feat_merge_xvar = list_fit_args$xvar,
    yvar = list_fit_args$yvar,
    config = list(int_maxrows = 0L)
  ),
  file.path(fixture_dir, "assemble", "list_assemble_args.rds"),
  compress = "xz",
  version = 3
)

message(
  "Created Spark fixtures: 2,400 observations, four Parquet parts, ",
  "two five-fold CV partitions, fit parameters, seven malformed fitting ",
  "inputs, three assembler datasets, and two prediction grids with keys."
)
