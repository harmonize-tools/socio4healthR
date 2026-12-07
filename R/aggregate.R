# R wrappers for socio4health.aggregate

#' Weighted Shares of Harmonized Categories
#' @param tables Named list with `households` and/or `persons` record tables.
#' @param schema Python `Schema` object.
#' @param by Columns identifying each geographic or temporal unit.
#' @param weight Weight column name.
#' @param totals Optional named list mapping table levels to total columns.
#' @param as_data_frame Convert the pandas result to an R data.frame.
#' @return Shares and totals as an R data.frame or pandas DataFrame.
#' @export
s4h_shares <- function(tables, schema, by, weight = "WEIGHT",
                       totals = NULL, as_data_frame = TRUE) {
  if (!is.list(tables) || is.null(names(tables)) ||
      any(!nzchar(names(tables)))) {
    stop("`tables` must be a named list of record tables.", call. = FALSE)
  }
  result <- .s4h_get_module()$s4h_shares(
    tables, schema, by = as.list(by), weight = weight, totals = totals
  )
  if (isTRUE(as_data_frame)) reticulate::py_to_r(result) else result
}

#' Check Record IDs, Weights and Category Codes
#' @param df Record table as an R data.frame or pandas DataFrame.
#' @param schema Python `Schema` object.
#' @param ids One or more ID column names.
#' @param weight Weight column name.
#' @param as_data_frame Convert the checked table to an R data.frame.
#' @return List with `data` (checked table) and `summary` (named list).
#' @export
s4h_check_records <- function(df, schema, ids, weight = "WEIGHT",
                              as_data_frame = TRUE) {
  ids <- if (length(ids) == 1L) ids else as.list(ids)
  result <- .s4h_get_module()$s4h_check_records(
    df, schema, ids = ids, weight = weight
  )
  parts <- reticulate::iterate(result, simplify = FALSE)
  list(
    data = if (isTRUE(as_data_frame)) reticulate::py_to_r(parts[[1L]]) else parts[[1L]],
    summary = reticulate::py_to_r(parts[[2L]])
  )
}
