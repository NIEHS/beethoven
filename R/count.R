################################################################################
# Count observations per site without collecting the full dataset
#' Count Parquet observations by site
#'
#' Aggregate row counts across Parquet files using DuckDB.
#'
#' @param input Character vector of Parquet files or directories.
#' @param site_id Name of the site identifier column. Defaults to `"site_id"`.
#'
#' @return A data frame with the supplied site column and `n_obs` row counts.
#'   Row order is unspecified. Counts include all rows, including duplicates.
#' @seealso [parquet_connect()], [beethoven::select_best()]
#' @export
count_sites <- function(
  input,
  site_id = "site_id"
) {
  # ----------------------------------------------------------------------------
  # Open the dataset and quote the grouping column.
  checkmate::assert_string(site_id, min.chars = 1L)
  db_connection <- parquet_connect(input)
  on.exit(parquet_close(db_connection), add = TRUE)
  chr_site_sql <- as.character(DBI::dbQuoteIdentifier(db_connection, site_id))
  # ----------------------------------------------------------------------------
  # Return one count per site and release the connection.
  DBI::dbGetQuery(
    db_connection,
    paste0(
      "SELECT ",
      chr_site_sql,
      ", COUNT(*) AS n_obs FROM parquet_data ",
      "GROUP BY ",
      chr_site_sql
    )
  )
}
