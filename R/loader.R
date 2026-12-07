# R wrapper for socio4health.loader

#' Export DataFrames with socio4health
#'
#' Writes a pandas or Dask DataFrame, a list of DataFrames, or a named list of
#' DataFrames to Parquet, CSV, or DuckDB. Existing outputs are preserved unless
#' `overwrite = TRUE`.
#'
#' @param dfs A DataFrame, a list of DataFrames, or a named list by table.
#' @param path Output directory for Parquet/CSV or database file for DuckDB.
#' @param format One of `"parquet"`, `"csv"`, or `"duckdb"`.
#' @param names Optional table names for a list of DataFrames.
#' @param overwrite Replace existing tables.
#' @param single_file Write each CSV table to one file.
#' @param partition_on Parquet partition column or columns.
#' @param ... Format-specific arguments passed to Python.
#'
#' @return Named character vector mapping table names to written paths.
#' @export
s4h_export <- function(dfs, path, format = c("parquet", "csv", "duckdb"),
                       names = NULL, overwrite = FALSE, single_file = TRUE,
                       partition_on = NULL, ...) {
  format <- match.arg(format)
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path)) {
    stop("`path` must be a non-empty path.", call. = FALSE)
  }
  if (!is.null(names)) names <- as.list(names)
  if (!is.null(partition_on) && length(partition_on) > 1L) {
    partition_on <- as.list(partition_on)
  }
  result <- .s4h_get_module()$s4h_export(
    dfs = dfs, path = path, format = format, names = names,
    overwrite = overwrite, single_file = single_file,
    partition_on = partition_on, ...
  )
  unlist(reticulate::py_to_r(result), use.names = TRUE)
}
