################################################################################
# Calculate annual TRI covariates and apply training PCA at Uber H3 locations.

################################################################################
# Load libraries.
library(amadeusdb)
library(kernlab)

################################################################################
# Import configured variables and inputs.
chr_config_dir <- snakemake@params[["chr_config_dir"]]
int_config_radii <- snakemake@params[["int_config_radii"]]
int_init_years <- qs2::qs_read(snakemake@input[["int_init_years"]])
sf_grid_sites_sp <- qs2::qs_read(snakemake@input[["sf_grid_sites_sp"]])
list_train_feat_tri_pca <- qs2::qs_read(snakemake@input[[
  "list_train_feat_tri_pca"
]])

################################################################################
# Use the same air-release fields, decay ranges, and PCA inputs as training.
chr_tri_variables <- c("FUGITIVE_AIR", "STACK_AIR")
chr_tri_columns <- list_train_feat_tri_pca$columns
int_grid_tri_batch <- 5000L

################################################################################
# Extract or reuse the full grid across all configured reporting years.
# Rebuild raw caches when sites, decay ranges, or source releases change.
chr_raw_parquet <- amadeusdb::sedona_tri(
  year = int_init_years,
  input = file.path(chr_config_dir, "tri"),
  output = "output/grid/feat/tri/raw",
  locs = sf_grid_sites_sp[, "site_id"],
  locs_id = "site_id",
  variables = chr_tri_variables,
  decay_range = int_config_radii,
  radius = 0L,
  batch = 1L
)

################################################################################
# Read compressed Parquet through DuckDB and check keys across all years.
db_grid_feat_tri_connection <- beethoven::parquet_connect(chr_raw_parquet)
chr_grid_feat_tri_columns <- intersect(
  c("site_id", "year", chr_tri_columns),
  DBI::dbListFields(db_grid_feat_tri_connection, "parquet_data")
)
list_grid_feat_tri_reader_sptmpl <- beethoven::parquet_reader(
  connection = db_grid_feat_tri_connection,
  columns = chr_grid_feat_tri_columns,
  batch = int_grid_tri_batch
)

################################################################################
# Write each execution into its own directory, excluding earlier run files.
chr_grid_feat_tri <- "output/grid/feat/tri/join"
dir.create(chr_grid_feat_tri, recursive = TRUE, showWarnings = FALSE)
chr_grid_feat_tri_run_sptmpl <- tempfile("run_", tmpdir = chr_grid_feat_tri)
dir.create(chr_grid_feat_tri_run_sptmpl)

################################################################################
# Apply the saved training recipes and write each bounded row batch.
int_grid_batch <- 0L
repeat {
  db_grid_feat_tri_batch_sptmpl <-
    list_grid_feat_tri_reader_sptmpl$reader$read_next_batch()
  if (is.null(db_grid_feat_tri_batch_sptmpl)) {
    break
  }
  int_grid_batch <- int_grid_batch + 1L
  message("Applying training TRI PCA to grid batch: ", int_grid_batch)
  dt_grid_feat_tri_raw <- data.table::as.data.table(
    as.data.frame(db_grid_feat_tri_batch_sptmpl)
  )
  for (chr_column in setdiff(chr_tri_columns, names(dt_grid_feat_tri_raw))) {
    data.table::set(dt_grid_feat_tri_raw, j = chr_column, value = 0)
  }
  data.table::setnafill(dt_grid_feat_tri_raw, fill = 0, cols = chr_tri_columns)
  dt_grid_feat_tri_sptmpl <- dt_grid_feat_tri_raw[,
    c("site_id", "year"),
    with = FALSE
  ]
  for (int_radius in int_config_radii) {
    chr_columns <- grep(
      sprintf("_%05d$", int_radius),
      chr_tri_columns,
      value = TRUE
    )
    df_tri_radius <- as.data.frame(
      dt_grid_feat_tri_raw[, chr_columns, with = FALSE]
    )
    df_tri_pca <- recipes::bake(
      list_train_feat_tri_pca$recipe[[sprintf("%05d", int_radius)]],
      new_data = df_tri_radius
    )
    stopifnot(ncol(df_tri_pca) == 5L, all(is.finite(as.matrix(df_tri_pca))))
    names(df_tri_pca) <- sprintf("TRI_%s_%05d", names(df_tri_pca), int_radius)
    dt_grid_feat_tri_sptmpl <- cbind(dt_grid_feat_tri_sptmpl, df_tri_pca)
    rm(df_tri_radius, df_tri_pca)
  }
  sedonadb::sd_write_parquet(
    dt_grid_feat_tri_sptmpl,
    path = file.path(
      chr_grid_feat_tri_run_sptmpl,
      sprintf("part_%08d.parquet", int_grid_batch)
    ),
    single_file_output = TRUE
  )
  rm(
    db_grid_feat_tri_batch_sptmpl,
    dt_grid_feat_tri_raw,
    dt_grid_feat_tri_sptmpl
  )
  gc()
}
beethoven::parquet_close(list_grid_feat_tri_reader_sptmpl)

################################################################################
# Publish the completed run's annual Parquet paths for e90_merge.R.
db_grid_feat_tri_sptmpl <- list.files(
  chr_grid_feat_tri_run_sptmpl,
  pattern = "\\.parquet$",
  full.names = TRUE
)
stopifnot(length(db_grid_feat_tri_sptmpl) > 0L)
qs2::qs_save(
  db_grid_feat_tri_sptmpl,
  snakemake@output[["db_grid_feat_tri_sptmpl"]]
)
