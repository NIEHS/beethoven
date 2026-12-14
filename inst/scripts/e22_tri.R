################################################################################
# Calculate annual TRI covariates and apply training PCA at Uber H3 locations.

################################################################################
# Load libraries and source local functions.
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
stopifnot(setequal(int_config_radii, list_train_feat_tri_pca$radii))
dir.create("output/grid/feat/tri/raw", recursive = TRUE, showWarnings = FALSE)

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
# Read all annual grid covariates and match the saved training inputs.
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
dt_grid_feat_tri_raw <- sedonadb::sd_read_parquet(chr_raw_parquet) |>
  sedonadb::sd_select(dplyr::any_of(c("site_id", "year", chr_tri_columns))) |>
  sedonadb::sd_collect() |>
  data.table::as.data.table()
for (j in setdiff(chr_tri_columns, names(dt_grid_feat_tri_raw))) {
  dt_grid_feat_tri_raw[[j]] <- 0
}
data.table::setnafill(dt_grid_feat_tri_raw, fill = 0, cols = chr_tri_columns)
stopifnot(
  anyDuplicated(dt_grid_feat_tri_raw, by = c("site_id", "year")) == 0L
)

################################################################################
# Bake each fitted recipe across all grid sites and years without refitting.
dt_grid_feat_tri_sptmpl <- dt_grid_feat_tri_raw[,
  c("site_id", "year"),
  with = FALSE
]
for (r in int_config_radii) {
  chr_columns <- grep(sprintf("_%05d$", r), chr_tri_columns, value = TRUE)
  df_tri_radius <- as.data.frame(
    dt_grid_feat_tri_raw[, chr_columns, with = FALSE]
  )
  df_tri_pca <- recipes::bake(
    list_train_feat_tri_pca$recipe[[sprintf("%05d", r)]],
    new_data = df_tri_radius
  )
  stopifnot(ncol(df_tri_pca) == 5L, all(is.finite(as.matrix(df_tri_pca))))
  names(df_tri_pca) <- sprintf("TRI_%s_%05d", names(df_tri_pca), r)
  dt_grid_feat_tri_sptmpl <- cbind(dt_grid_feat_tri_sptmpl, df_tri_pca)
}

################################################################################
# Store baked PCA values as .parquet file(s).
chr_grid_feat_tri <- "output/grid/feat/tri/join/"
chr_grid_feat_tri1 <- list.files(chr_grid_feat_tri, full.names = TRUE)
sedonadb::sd_write_parquet(
  dt_grid_feat_tri_sptmpl,
  path = chr_grid_feat_tri,
  single_file_output = FALSE
)
chr_grid_feat_tri2 <- list.files(chr_grid_feat_tri, full.names = TRUE)
db_grid_feat_tri_sptmpl <- setdiff(chr_grid_feat_tri2, chr_grid_feat_tri1)

################################################################################
# Save the annual Parquet paths as the QS manifest consumed by e99_merge.
qs2::qs_save(
  db_grid_feat_tri_sptmpl,
  snakemake@output[["db_grid_feat_tri_sptmpl"]]
)
