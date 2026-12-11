################################################################################
# Calculate annual TRI covariates and apply training PCA at Uber H3 locations.

################################################################################
# Load libraries and source local functions.
library(amadeus)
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
# Limit distance calculations and PCA baking to 1,000 grid sites at a time.
int_grid_rows <- seq_len(nrow(sf_grid_sites_sp))
list_grid_sites <- split(int_grid_rows, ceiling(int_grid_rows / 1000L))

################################################################################
# Extract or reuse raw annual batches, then apply the saved training recipes.
# Rebuild raw caches when sites, decay ranges, or source releases change.
list_grid_feat_tri_annual <- lapply(
  int_init_years,
  function(y) {
    chr_batch_stamp <- sprintf(
      "%d0101_%d1231_%04d",
      y,
      y,
      seq_along(list_grid_sites)
    )
    chr_raw_parquet <- file.path(
      "output/grid/feat/tri/raw",
      paste0("tri_raw_", chr_batch_stamp, ".parquet")
    )
    if (any(!file.exists(chr_raw_parquet))) {
      vect_grid_tri <- amadeus::process_tri(
        path = file.path(chr_config_dir, "tri"),
        year = y,
        variables = chr_tri_variables
      )
    }

    vapply(
      seq_along(list_grid_sites),
      function(i) {
        if (file.exists(chr_raw_parquet[i])) {
          message("Skipping TRI calculation for year: ", y, ", batch: ", i)
          dt_tri <- data.table::as.data.table(
            arrow::read_parquet(chr_raw_parquet[i])
          )
        } else {
          message("Performing TRI calculation for year: ", y, ", batch: ", i)
          dt_tri <- amadeus::calculate_tri(
            from = vect_grid_tri,
            locs = sf_grid_sites_sp[list_grid_sites[[i]], "site_id"],
            locs_id = "site_id",
            decay_range = int_config_radii,
            geom = FALSE
          ) |>
            data.table::as.data.table()
          data.table::setnames(dt_tri, "time", "year")
          arrow::write_parquet(dt_tri, chr_raw_parquet[i])
        }

        # Match training inputs and its zero fill for missing release values.
        for (j in setdiff(chr_tri_columns, names(dt_tri))) {
          dt_tri[[j]] <- 0
        }
        data.table::setnafill(dt_tri, fill = 0, cols = chr_tri_columns)
        stopifnot(anyDuplicated(dt_tri, by = c("site_id", "year")) == 0L)
        dt_grid_feat_tri_sptmpl <- dt_tri[, c("site_id", "year"), with = FALSE]

        # Bake each fitted recipe; never estimate components from grid sites.
        for (r in int_config_radii) {
          chr_columns <- grep(
            sprintf("_%05d$", r),
            chr_tri_columns,
            value = TRUE
          )
          df_tri_radius <- as.data.frame(dt_tri[, chr_columns, with = FALSE])
          df_tri_pca <- recipes::bake(
            list_train_feat_tri_pca$recipe[[sprintf("%05d", r)]],
            new_data = df_tri_radius
          )
          stopifnot(
            ncol(df_tri_pca) == 5L,
            all(is.finite(as.matrix(df_tri_pca)))
          )
          names(df_tri_pca) <- sprintf("TRI_%s_%05d", names(df_tri_pca), r)
          dt_grid_feat_tri_sptmpl <- cbind(dt_grid_feat_tri_sptmpl, df_tri_pca)
        }

        # Reapply PCA on reruns so reduced outputs follow the training recipes.
        chr_parquet <- file.path(
          "output/grid/feat/tri",
          paste0("tri_pca_", chr_batch_stamp[i], ".parquet")
        )
        arrow::write_parquet(dt_grid_feat_tri_sptmpl, chr_parquet)
        chr_parquet
      },
      character(1)
    )
  }
)

################################################################################
# Save every annual site batch for the annual join in e99_merge.
db_grid_feat_tri_sptmpl <- unlist(list_grid_feat_tri_annual, use.names = FALSE)
qs2::qs_save(
  db_grid_feat_tri_sptmpl,
  snakemake@output[["db_grid_feat_tri_sptmpl"]]
)
