################################################################################
# Calculate scheduled annual TRI covariates using one fixed kernel PCA basis.

################################################################################
# Load libraries.
library(amadeusdb)
library(kernlab)

################################################################################
# Import the annual schedule and the persistent training transformation.
chr_config_dir <- snakemake@params[["chr_config_dir"]]
int_config_radii <- snakemake@params[["int_config_radii"]]
list_train_feat_schedule_annual_tmpl <- qs2::qs_read(
  snakemake@input[["list_train_feat_schedule_annual_tmpl"]]
)
chr_tri_variables <- c("FUGITIVE_AIR", "STACK_AIR")
chr_tri_basis <- "output/train/feat/tri/v1/list_train_feat_tri_pca.qs"

################################################################################
# Extract only unfinished tasks, preserving existing annual raw datasets.
list_tri_pending <- lapply(
  list_train_feat_schedule_annual_tmpl,
  function(list_task) {
    chr_completed <- beethoven::task_read("tri", list_task)
    if (!is.null(chr_completed)) {
      message("Skipping completed TRI year: ", list_task$years)
      return(NULL)
    }
    chr_directory <- beethoven::task_directory("tri", list_task)
    chr_raw <- file.path(chr_directory, "raw")
    dir.create(chr_raw, recursive = TRUE, showWarnings = FALSE)
    chr_raw_parquet <- file.path(
      chr_raw,
      sprintf(
        "tri_%d_%d.parquet",
        list_task$years,
        list_task$years
      )
    )
    if (!file.exists(chr_raw_parquet)) {
      chr_raw_parquet <- amadeusdb::sedona_tri(
        year = as.integer(list_task$years),
        input = file.path(chr_config_dir, "tri"),
        output = chr_raw,
        locs = list_task$sites[, "site_id"],
        locs_id = "site_id",
        variables = chr_tri_variables,
        decay_range = int_config_radii,
        radius = 0L,
        batch = 1L
      )
    }
    chr_raw_files <- unique(unlist(
      lapply(chr_raw_parquet, function(chr_path) {
        if (dir.exists(chr_path)) {
          list.files(
            chr_path,
            pattern = "\\.parquet$",
            full.names = TRUE,
            recursive = TRUE
          )
        } else {
          chr_path
        }
      }),
      use.names = FALSE
    ))
    stopifnot(length(chr_raw_files) > 0L)
    list(task = list_task, files = chr_raw_files)
  }
)
list_tri_pending <- Filter(Negate(is.null), list_tri_pending)

################################################################################
# Read pending raw rows only; a completed rerun does not collect or refit TRI.
list_tri_data <- lapply(list_tri_pending, function(list_pending) {
  sedonadb::sd_read_parquet(list_pending$files) |>
    sedonadb::sd_collect() |>
    data.table::as.data.table()
})
if (file.exists(chr_tri_basis)) {
  list_train_feat_tri_pca <- qs2::qs_read(chr_tri_basis)
} else {
  # Fit the initial basis jointly across all scheduled years.
  dt_train_feat_tri_raw <- data.table::rbindlist(list_tri_data, fill = TRUE)
  stopifnot(
    anyDuplicated(
      dt_train_feat_tri_raw,
      by = c("site_id", "year")
    ) ==
      0L
  )
  chr_tri_columns <- grep(
    "FUGITIVE|STACK",
    names(dt_train_feat_tri_raw),
    value = TRUE
  )
  data.table::setnafill(dt_train_feat_tri_raw, fill = 0, cols = chr_tri_columns)
  list_tri_recipes <- list()
  for (int_radius in int_config_radii) {
    chr_columns <- grep(
      sprintf("_%05d$", int_radius),
      chr_tri_columns,
      value = TRUE
    )
    stopifnot(length(chr_columns) > 0L)
    df_tri_radius <- as.data.frame(
      dt_train_feat_tri_raw[, chr_columns, with = FALSE]
    )
    recipe_tri <- recipes::recipe(~., data = df_tri_radius) |>
      recipes::step_zv(recipes::all_predictors()) |>
      recipes::step_normalize(recipes::all_predictors()) |>
      recipes::step_kpca(recipes::all_predictors(), num_comp = 5L) |>
      recipes::prep(training = df_tri_radius, retain = FALSE)
    list_tri_recipes[[sprintf("%05d", int_radius)]] <- recipe_tri
  }
  list_train_feat_tri_pca <- list(
    recipe = list_tri_recipes,
    columns = chr_tri_columns,
    years = sort(unique(as.integer(dt_train_feat_tri_raw$year))),
    radii = as.integer(int_config_radii)
  )
  dir.create(dirname(chr_tri_basis), recursive = TRUE, showWarnings = FALSE)
  qs2::qs_save(list_train_feat_tri_pca, chr_tri_basis)
}

################################################################################
# Apply the saved basis to new rows so scores remain comparable across versions.
for (int_i in seq_along(list_tri_pending)) {
  list_task <- list_tri_pending[[int_i]]$task
  dt_train_feat_tri_raw <- list_tri_data[[int_i]]
  stopifnot(
    anyDuplicated(
      dt_train_feat_tri_raw,
      by = c("site_id", "year")
    ) ==
      0L
  )
  chr_tri_columns <- list_train_feat_tri_pca$columns
  for (chr_column in setdiff(chr_tri_columns, names(dt_train_feat_tri_raw))) {
    dt_train_feat_tri_raw[[chr_column]] <- 0
  }
  data.table::setnafill(dt_train_feat_tri_raw, fill = 0, cols = chr_tri_columns)
  dt_train_feat_tri_sptmpl <- dt_train_feat_tri_raw[,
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
      dt_train_feat_tri_raw[, chr_columns, with = FALSE]
    )
    df_tri_pca <- recipes::bake(
      list_train_feat_tri_pca$recipe[[sprintf("%05d", int_radius)]],
      new_data = df_tri_radius
    )
    stopifnot(ncol(df_tri_pca) == 5L, all(is.finite(as.matrix(df_tri_pca))))
    names(df_tri_pca) <- sprintf("TRI_%s_%05d", names(df_tri_pca), int_radius)
    dt_train_feat_tri_sptmpl <- cbind(dt_train_feat_tri_sptmpl, df_tri_pca)
  }
  chr_join <- file.path(beethoven::task_directory("tri", list_task), "join")
  dir.create(chr_join, recursive = TRUE, showWarnings = FALSE)
  chr_before <- list.files(chr_join, pattern = "\\.parquet$", full.names = TRUE)
  sedonadb::sd_write_parquet(
    dt_train_feat_tri_sptmpl,
    path = chr_join,
    single_file_output = FALSE
  )
  chr_after <- list.files(chr_join, pattern = "\\.parquet$", full.names = TRUE)
  beethoven::task_save("tri", list_task, setdiff(chr_after, chr_before))
}

################################################################################
# Keep the public recipe output and cumulative annual manifest at stable paths.
qs2::qs_save(
  list_train_feat_tri_pca,
  snakemake@output[["list_train_feat_tri_pca"]]
)
db_train_feat_tri_sptmpl <- beethoven::source_manifest("tri")
qs2::qs_save(
  db_train_feat_tri_sptmpl,
  snakemake@output[["db_train_feat_tri_sptmpl"]]
)
