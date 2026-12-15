################################################################################
# Calculate annual TRI covariates and legacy kernel PCA at AQS locations.

################################################################################
# Load libraries and source local functions.
library(amadeusdb)
library(kernlab)

################################################################################
# Import configured variables and inputs.
chr_config_dir <- snakemake@params[["chr_config_dir"]]
int_config_radii <- snakemake@params[["int_config_radii"]]
int_init_years <- qs2::qs_read(snakemake@input[["int_init_years"]])
sf_train_sites_sp <- qs2::qs_read(snakemake@input[["sf_train_sites_sp"]])

################################################################################
# Retain the air-release fields used by the legacy TRI reduction.
chr_tri_variables <- c("FUGITIVE_AIR", "STACK_AIR")

################################################################################
# Extract or reuse all training sites across the configured reporting years.
# Rebuild raw caches when sites, decay ranges, or source releases change.
chr_raw_parquet <- amadeusdb::sedona_tri(
  year = int_init_years,
  input = file.path(chr_config_dir, "tri"),
  output = "output/train/feat/tri/raw",
  locs = sf_train_sites_sp[, "site_id"],
  locs_id = "site_id",
  variables = chr_tri_variables,
  decay_range = int_config_radii,
  radius = 0L,
  batch = 1L
)

################################################################################
# Read all annual training covariates and fill missing release values with zero.
chr_raw_parquet <- unique(unlist(
  lapply(chr_raw_parquet, function(p) {
    if (dir.exists(p)) {
      list.files(
        p,
        pattern = "\\.parquet$",
        full.names = TRUE,
        recursive = TRUE
      )
    } else {
      p
    }
  }),
  use.names = FALSE
))
stopifnot(length(chr_raw_parquet) > 0L)
dt_train_feat_tri_raw <- sedonadb::sd_read_parquet(chr_raw_parquet) |>
  sedonadb::sd_collect() |>
  data.table::as.data.table()
chr_tri_columns <- grep(
  "FUGITIVE|STACK",
  names(dt_train_feat_tri_raw),
  value = TRUE
)
data.table::setnafill(dt_train_feat_tri_raw, fill = 0, cols = chr_tri_columns)
stopifnot(
  anyDuplicated(dt_train_feat_tri_raw, by = c("site_id", "year")) == 0L
)

################################################################################
# Fit five normalized kernel components per distance across all study years.
# Fit jointly so component definitions are consistent across reporting years.
dt_train_feat_tri_sptmpl <- dt_train_feat_tri_raw[,
  c("site_id", "year"),
  with = FALSE
]
list_tri_recipes <- list()
for (r in int_config_radii) {
  chr_columns <- grep(sprintf("_%05d$", r), chr_tri_columns, value = TRUE)
  stopifnot(length(chr_columns) > 0L)
  df_tri_radius <- as.data.frame(
    dt_train_feat_tri_raw[, chr_columns, with = FALSE]
  )
  recipe_tri <- recipes::recipe(~., data = df_tri_radius) |>
    recipes::step_zv(recipes::all_predictors()) |>
    recipes::step_normalize(recipes::all_predictors()) |>
    recipes::step_kpca(recipes::all_predictors(), num_comp = 5L) |>
    recipes::prep(training = df_tri_radius, retain = FALSE)
  df_tri_pca <- recipes::bake(recipe_tri, new_data = df_tri_radius)
  stopifnot(ncol(df_tri_pca) == 5L, all(is.finite(as.matrix(df_tri_pca))))
  names(df_tri_pca) <- sprintf("TRI_%s_%05d", names(df_tri_pca), r)
  dt_train_feat_tri_sptmpl <- cbind(dt_train_feat_tri_sptmpl, df_tri_pca)
  list_tri_recipes[[sprintf("%05d", r)]] <- recipe_tri
}

################################################################################
# Save fitted recipes and input columns for the same transformation on grids.
list_train_feat_tri_pca <- list(
  recipe = list_tri_recipes,
  columns = chr_tri_columns,
  years = as.integer(int_init_years),
  radii = as.integer(int_config_radii)
)
qs2::qs_save(
  list_train_feat_tri_pca,
  snakemake@output[["list_train_feat_tri_pca"]]
)

################################################################################
# Store fitted PCA values as .parquet file(s).
chr_train_feat_tri <- "output/train/feat/tri/join/"
chr_train_feat_tri1 <- list.files(chr_train_feat_tri, full.names = TRUE)
sedonadb::sd_write_parquet(
  dt_train_feat_tri_sptmpl,
  path = chr_train_feat_tri,
  single_file_output = FALSE
)
chr_train_feat_tri2 <- list.files(chr_train_feat_tri, full.names = TRUE)
db_train_feat_tri_sptmpl <- setdiff(chr_train_feat_tri2, chr_train_feat_tri1)

################################################################################
# Save the annual Parquet paths as the QS manifest consumed by c99_merge.
qs2::qs_save(
  db_train_feat_tri_sptmpl,
  snakemake@output[["db_train_feat_tri_sptmpl"]]
)
