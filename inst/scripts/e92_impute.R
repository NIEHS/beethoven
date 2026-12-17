################################################################################
# Impute grid predictors using the saved training fit in bounded row batches.

################################################################################
# Load libraries.
library(beethoven)

################################################################################
# Import merged grid paths and training preprocessing artifacts.
db_grid_feat_merge_sptmpl <- qs2::qs_read(snakemake@input[[
  "db_grid_feat_merge_sptmpl"
]])
chr_train_feat_dvar <- qs2::qs_read(snakemake@input[["chr_train_feat_dvar"]])
chr_train_feat_xvar <- qs2::qs_read(snakemake@input[["chr_train_feat_xvar"]])
list_train_feat_fits <- qs2::qs_read(snakemake@input[["list_train_feat_fits"]])
int_grid_impute_batch <- snakemake@params[["int_grid_impute_batch"]]
checkmate::assert_count(int_grid_impute_batch, positive = TRUE)

################################################################################
# Read compressed Parquet through DuckDB and stream Arrow record batches.
# Arrow receives decoded values, so its Parquet codec support is not required.
db_grid_feat_connection <- DBI::dbConnect(
  duckdb::duckdb(shared_home = FALSE),
  dbdir = ":memory:",
  config = list(threads = "1")
)
chr_grid_feat_query <- paste0(
  "SELECT ",
  paste(DBI::dbQuoteIdentifier(
    db_grid_feat_connection,
    c(chr_train_feat_dvar, chr_train_feat_xvar)
  ), collapse = ", "),
  " FROM read_parquet([",
  paste(DBI::dbQuoteString(
    db_grid_feat_connection,
    db_grid_feat_merge_sptmpl
  ), collapse = ", "),
  "], union_by_name = true)"
)
db_grid_feat_result <- DBI::dbSendQuery(
  db_grid_feat_connection,
  chr_grid_feat_query,
  arrow = TRUE
)
db_grid_feat_reader_sptmpl <- duckdb::duckdb_fetch_record_batch(
  db_grid_feat_result,
  chunk_size = int_grid_impute_batch
)

################################################################################
# Write each execution into its own directory, excluding earlier run files.
chr_grid_feat_impute_sptmpl <- file.path(
  dirname(snakemake@output[["db_grid_feat_sptmpl"]]),
  "impute"
)
dir.create(chr_grid_feat_impute_sptmpl, recursive = TRUE, showWarnings = FALSE)
chr_grid_feat_impute_run_sptmpl <- tempfile(
  "run_",
  tmpdir = chr_grid_feat_impute_sptmpl
)
dir.create(chr_grid_feat_impute_run_sptmpl)

################################################################################
# Apply fixed training column factors.
# Retain identifiers and observed predictor values.
int_grid_batch <- 0L
repeat {
  db_grid_feat_batch_sptmpl <- db_grid_feat_reader_sptmpl$read_next_batch()
  if (is.null(db_grid_feat_batch_sptmpl)) {
    break
  }
  int_grid_batch <- int_grid_batch + 1L
  message("Imputing grid batch: ", int_grid_batch)
  dt_grid_feat_merge_sptmpl <- data.table::as.data.table(
    as.data.frame(db_grid_feat_batch_sptmpl)
  )
  list_grid_feat_impute_sptmpl <- beethoven::impute(
    as.matrix(dt_grid_feat_merge_sptmpl[, chr_train_feat_xvar, with = FALSE]),
    fit = list_train_feat_fits
  )
  data.table::set(
    dt_grid_feat_merge_sptmpl,
    j = chr_train_feat_xvar,
    value = data.table::as.data.table(list_grid_feat_impute_sptmpl$imputed)
  )
  sedonadb::sd_write_parquet(
    dt_grid_feat_merge_sptmpl,
    file.path(
      chr_grid_feat_impute_run_sptmpl,
      sprintf("part_%08d.parquet", int_grid_batch)
    ),
    single_file_output = TRUE
  )
  rm(
    db_grid_feat_batch_sptmpl,
    dt_grid_feat_merge_sptmpl,
    list_grid_feat_impute_sptmpl
  )
  gc()
}
db_grid_feat_reader_sptmpl$Close()
DBI::dbClearResult(db_grid_feat_result)
DBI::dbDisconnect(db_grid_feat_connection, shutdown = TRUE)

################################################################################
# Publish only the completed run's Parquet paths for base grid prediction.
db_grid_feat_sptmpl <- list.files(
  chr_grid_feat_impute_run_sptmpl,
  full.names = TRUE,
  pattern = "\\.parquet$"
)
qs2::qs_save(db_grid_feat_sptmpl, snakemake@output[["db_grid_feat_sptmpl"]])
