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

.s4h_has_attr <- function(obj, name) {
  if (inherits(obj, "python.builtin.object")) {
    reticulate::py_has_attr(obj, name)
  } else {
    !is.null(obj[[name]])
  }
}

.s4h_as_py_rules <- function(rules, arg = "rules") {
  bad <- function(msg) stop("`", arg, "` ", msg, call. = FALSE)
  if (!is.list(rules) || length(rules) == 0L || !is.null(names(rules))) {
    bad("must be a non-empty unnamed list of rules.")
  }
  lapply(rules, function(rule) {
    when <- if (is.list(rule)) rule[["when"]] else NULL
    if (!is.list(when) || length(when) == 0L ||
        is.null(names(when)) || any(!nzchar(names(when)))) {
      bad("entries must each have `when`, a named list of column = codes.")
    }
    if (length(rule[["code"]]) != 1L) {
      bad("entries must each have a single `code`.")
    }
    list(when = lapply(when, function(codes) as.list(.s4h_whole_to_int(codes))),
         code = .s4h_whole_to_int(rule[["code"]]))
  })
}

# Python compares codes as text: an R double 3 would become "3.0" and never
# match a code "3", so whole-number doubles are sent as integers.
.s4h_whole_to_int <- function(x) {
  if (is.double(x) && all(is.finite(x)) && all(x == trunc(x)) &&
      all(abs(x) <= .Machine$integer.max)) {
    as.integer(x)
  } else {
    x
  }
}

#' Derive One Code from Conditions on Several Columns
#'
#' Creates `target` with the code of the first rule whose conditions a record
#' meets. A record meets a rule when every column in `when` holds one of the
#' listed codes. Rules are checked in order; records meeting none stay empty.
#' Requires socio4health from GitHub main (not in PyPI 1.1.0).
#'
#' @param df pandas or R DataFrame.
#' @param rules Unnamed list of rules in priority order, each
#'   `list(when = list(column = codes, ...), code = code)`.
#' @param target Output column name.
#' @param as_data_frame Convert the result to an R data.frame.
#' @return DataFrame with the derived code, or `df` unchanged if it lacks any
#'   column the rules use.
#' @examples
#' \dontrun{
#' rules <- list(
#'   list(when = list(P3043 = 4:10), code = 4),
#'   list(when = list(P3042 = 3, P3042S1 = 5), code = 2),
#'   list(when = list(P3042 = 1:3), code = 1)
#' )
#' s4h_code_from_rules(geih, rules, "P3042C")
#' }
#' @export
s4h_code_from_rules <- function(df, rules, target, as_data_frame = TRUE) {
  rules <- .s4h_as_py_rules(rules)
  if (!is.character(target) || length(target) != 1L || !nzchar(target)) {
    stop("`target` must be a single column name.", call. = FALSE)
  }
  utils <- .s4h_harmonizer_utils()
  if (!.s4h_has_attr(utils, "s4h_code_from_rules")) {
    stop(
      "s4h_code_from_rules() requires socio4health from GitHub main ",
      "(not in PyPI 1.1.0). Install it from ",
      "https://github.com/harmonize-tools/socio4health or a local checkout. ",
      "Then, before loading socio4healthR in a new R session, set ",
      "`options(socio4healthR.use_managed_python = FALSE)` and ",
      "`Sys.setenv(RETICULATE_PYTHON = \"<path to that python>\")`.",
      call. = FALSE
    )
  }
  result <- utils$s4h_code_from_rules(df, rules, target)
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
