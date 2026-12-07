################################################################################
# Calculate GMTED covariates at unique AQS locations (spatial only).

################################################################################
# Load libraries and source local functions.
library(amadeus)

################################################################################
# Import configured variables and inputs.
chr_config_dir <- snakemake@params[["chr_config_dir"]]
int_config_radii <- snakemake@params[["int_config_radii"]]
sf_grid_sites_sp <- qs2::qs_read(snakemake@input[["sf_grid_sites_sp"]])

################################################################################
# Define GMTED variables and iteration vector.
df_iter_code_gmted <- data.frame(
  variable = c(
    "Breakline Emphasis",
    "Systematic Subsample",
    "Median Statistic",
    "Minimum Statistic",
    "Mean Statistic",
    "Maximum Statistic",
    "Standard Deviation Statistic"
  ),
  code = c("be", "ds", "md", "mi", "mn", "mx", "sd")
)
df_iter_radii_gmted <- expand.grid(
  variable = df_iter_code_gmted$variable,
  radius = int_config_radii
)
df_iter_gmted <- merge(df_iter_code_gmted, df_iter_radii_gmted, by = "variable")
list_iter_gmted <- split(df_iter_gmted, seq_len(nrow(df_iter_gmted)))

################################################################################
# Extract GMTED values at AQS locations.
list_grid_feat_gmted_sp <- lapply(
  list_iter_gmted,
  function(x) {
    chr_parquet <- paste0(
      "output/grid/feat/gmted/gmted_",
      gsub(" ", "_", tolower(x$code)),
      "_",
      x$radius,
      ".parquet"
    )
    if (file.exists(chr_parquet)) {
      message("Skipping calculation for variable: ", x$variable)
    } else {
      message("Performing calculation for variable: ", x$variable)
      df_x <- amadeus::calculate_gmted(
        from = amadeus::process_gmted(
          variable = c(x$variable, "7.5 arc-seconds"),
          path = file.path(
            chr_config_dir,
            "gmted",
            "data_files",
            paste0(x$code, "75_grd")
          )
        ),
        locs = sf_grid_sites_sp,
        locs_id = "site_id",
        radius = x$radius
      )
      arrow::write_parquet(df_x, chr_parquet)
    }
    gc(verbose = FALSE)
    data.table::data.table(arrow::read_parquet(chr_parquet))
  }
)

################################################################################
# Join disparate variable-specific .parquet files into one database.
dt_grid_feat_gmted_sp <- beethoven::reduce_merge(
  list_in = list_grid_feat_gmted_sp,
  by = "site_id",
  all.x = TRUE,
  all.y = TRUE
)

################################################################################
# Save data as .parquet file.
db_grid_feat_gmted_sp <- snakemake@output[["db_grid_feat_gmted_sp"]]
arrow::write_parquet(dt_grid_feat_gmted_sp, db_grid_feat_gmted_sp)
