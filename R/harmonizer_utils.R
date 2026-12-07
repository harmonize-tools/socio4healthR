# R wrappers for new public functions in socio4health.utils.harmonizer_utils

.s4h_harmonizer_utils <- function() {
  .s4h_get_module("socio4health.utils.harmonizer_utils")
}

#' Attach Expansion Factors to Survey Tables
#' @param dfs List of Dask or pandas DataFrames.
#' @param factor_col Expansion factor column.
#' @param id_col One or more ID columns.
#' @param fallback_col Optional fallback factor column.
#' @param return_as `"data.frame"` or `"pandas"`.
#' @return List of DataFrames.
#' @export
s4h_merge_factor <- function(dfs, factor_col, id_col, fallback_col = NULL,
                             return_as = c("data.frame", "pandas")) {
  return_as <- match.arg(return_as)
  id_col <- if (length(id_col) == 1L) id_col else as.list(id_col)
  result <- .s4h_harmonizer_utils()$merge_factor(
    dfs, factor_col, id_col, fallback_col = fallback_col
  )
  .s4h_convert_dataframe_list(result, return_as)
}

#' Use the Person Expansion Factor
#' @param dfs List of Dask or pandas DataFrames.
#' @param factor_col Pipeline weight column.
#' @param person_factor_col Person-level weight column.
#' @param person_id_col Person ID columns.
#' @param return_as `"data.frame"` or `"pandas"`.
#' @return List of DataFrames.
#' @export
s4h_use_person_factor <- function(dfs, factor_col, person_factor_col,
                                  person_id_col,
                                  return_as = c("data.frame", "pandas")) {
  return_as <- match.arg(return_as)
  result <- .s4h_harmonizer_utils()$use_person_factor(
    dfs, factor_col, person_factor_col, as.list(person_id_col)
  )
  .s4h_convert_dataframe_list(result, return_as)
}

#' Keep Only Columns Needed by a Survey Pipeline
#' @param dfs List of Dask or pandas DataFrames.
#' @param keep Column names to keep.
#' @param return_as `"dask"`, `"pandas"`, or `"data.frame"`.
#' @return List of DataFrames.
#' @export
s4h_prune_columns <- function(dfs, keep,
                              return_as = c("dask", "pandas", "data.frame")) {
  return_as <- match.arg(return_as)
  result <- .s4h_harmonizer_utils()$prune_columns(dfs, as.list(keep))
  .s4h_convert_dataframe_list(result, return_as)
}

#' Raw Source Columns in a Mapping
#' @param column_mapping Named list of source to harmonized column names.
#' @return Character vector of raw source columns.
#' @export
s4h_mapping_source_columns <- function(column_mapping) {
  unlist(reticulate::py_to_r(
    .s4h_harmonizer_utils()$mapping_source_columns(column_mapping)
  ), use.names = FALSE)
}

#' Coalesce Source Columns in Priority Order
#' @param df pandas or R DataFrame.
#' @param sources Source column names in priority order.
#' @param target Output column name.
#' @param keep Source columns to retain.
#' @param as_data_frame Convert the result to an R data.frame.
#' @return DataFrame with the coalesced column.
#' @export
s4h_coalesce_columns <- function(df, sources, target, keep = character(),
                                 as_data_frame = TRUE) {
  result <- .s4h_harmonizer_utils()$s4h_coalesce_columns(
    df, as.list(sources), target, keep = as.list(keep)
  )
  if (isTRUE(as_data_frame)) reticulate::py_to_r(result) else result
}

#' Derive One Code from Yes/No Flag Columns
#' @param df pandas or R DataFrame.
#' @param flags Named list mapping flag columns to output codes.
#' @param target Output column name.
#' @param flag_value Value meaning yes.
#' @param as_data_frame Convert the result to an R data.frame.
#' @return DataFrame with the derived code.
#' @export
s4h_code_from_flags <- function(df, flags, target, flag_value = "1",
                                as_data_frame = TRUE) {
  if (!is.list(flags) || is.null(names(flags))) {
    stop("`flags` must be a named list.", call. = FALSE)
  }
  result <- .s4h_harmonizer_utils()$s4h_code_from_flags(
    df, flags, target, flag_value = flag_value
  )
  if (isTRUE(as_data_frame)) reticulate::py_to_r(result) else result
}

#' Rename Survey Columns for a Year
#' @param dfs List of Dask or pandas DataFrames.
#' @param year Survey year.
#' @param year_mappings Named list of column mappings.
#' @param return_as `"data.frame"` or `"pandas"`.
#' @return List of DataFrames.
#' @export
s4h_harmonize_columns_by_year <- function(dfs, year, year_mappings,
                                          return_as = c("data.frame", "pandas")) {
  return_as <- match.arg(return_as)
  result <- .s4h_harmonizer_utils()$harmonize_columns_by_year(
    dfs, as.integer(year), year_mappings
  )
  .s4h_convert_dataframe_list(result, return_as)
}

#' Apply Survey Value Mappings for a Year
#' @param dfs List of Dask or pandas DataFrames.
#' @param year Survey year.
#' @param value_mappings Named list of code mappings.
#' @param column_aliases Optional named list of column aliases.
#' @param return_as `"data.frame"` or `"pandas"`.
#' @return List of DataFrames.
#' @export
s4h_apply_value_mappings <- function(dfs, year, value_mappings,
                                     column_aliases = NULL,
                                     return_as = c("data.frame", "pandas")) {
  return_as <- match.arg(return_as)
  result <- .s4h_harmonizer_utils()$apply_value_mappings(
    dfs, as.integer(year), value_mappings, column_aliases = column_aliases
  )
  .s4h_convert_dataframe_list(result, return_as)
}
