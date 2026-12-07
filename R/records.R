# R wrappers for socio4health.records

#' Normalize Survey Codes
#' @param series R vector or Python pandas Series.
#' @param as_r Convert the result to an R vector.
#' @return Cleaned codes as an R vector or Python Series.
#' @export
s4h_clean_codes <- function(series, as_r = TRUE) {
  if (!inherits(series, "python.builtin.object")) {
    series <- .s4h_get_module("pandas")$Series(series)
  }
  result <- .s4h_get_module("socio4health.records")$s4h_clean_codes(series)
  if (isTRUE(as_r)) reticulate::py_to_r(result) else result
}

#' Harmonize One Survey Year into Record Tables
#' @param survey Python `Survey` object.
#' @param schema Python `Schema` object.
#' @param year Survey year.
#' @param scratch_dir Directory for extracted archive files.
#' @param cache_parquet Cache parsed text files as Parquet.
#' @param as_data_frame Convert result tables to R data.frames.
#' @return Named list with `households` and `persons` tables or `NULL` values.
#' @export
s4h_harmonize_records <- function(survey, schema, year, scratch_dir,
                                  cache_parquet = TRUE, as_data_frame = TRUE) {
  result <- .s4h_get_module()$s4h_harmonize_records(
    survey, schema, as.integer(year), scratch_dir,
    cache_parquet = cache_parquet
  )
  if (isTRUE(as_data_frame)) reticulate::py_to_r(result) else result
}

#' Fingerprint Survey Inputs and Pipeline Code
#' @param survey Python `Survey` object.
#' @param schema Python `Schema` object.
#' @return Short hexadecimal hash.
#' @export
s4h_fingerprint <- function(survey, schema) {
  as.character(reticulate::py_to_r(.s4h_get_module()$s4h_fingerprint(survey, schema)))
}

#' Build Harmonized Records for Survey Years
#'
#' Writes one Parquet table per year and level, plus a run report. The R
#' wrapper uses one Python worker because embedded Python multiprocessing is
#' not reliable in an R session on Windows and macOS.
#'
#' @param survey Python `Survey` object.
#' @param schema Python `Schema` object.
#' @param output_dir Output directory.
#' @param years Optional years; defaults to all survey years.
#' @param resume Skip years whose inputs have not changed.
#' @param cache_parquet Cache parsed text files as Parquet.
#' @param workers Must be `1L` when called from R.
#' @param as_data_frame Convert the Python report to an R data.frame.
#' @return Run report as an R data.frame or Python pandas DataFrame.
#' @export
s4h_build_records <- function(survey, schema, output_dir, years = NULL,
                              resume = TRUE, cache_parquet = TRUE, workers = 1L,
                              as_data_frame = TRUE) {
  if (!identical(as.integer(workers), 1L)) {
    stop("`workers` must be 1 when Python is embedded in R.", call. = FALSE)
  }
  if (!is.null(years)) years <- as.list(as.integer(years))
  result <- .s4h_get_module()$s4h_build_records(
    survey, schema, output_dir, years = years, resume = resume,
    cache_parquet = cache_parquet, workers = 1L
  )
  if (isTRUE(as_data_frame)) reticulate::py_to_r(result) else result
}
