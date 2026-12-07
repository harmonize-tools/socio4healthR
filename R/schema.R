# R wrappers for socio4health.Schema

#' Create a Harmonized Variable Schema
#'
#' @param variables Named list mapping variable names to their definitions.
#' @return Python `Schema` object.
#' @export
s4h_schema <- function(variables) {
  if (!is.list(variables) || is.null(names(variables)) ||
      anyNA(names(variables)) || any(!nzchar(names(variables)))) {
    stop("`variables` must be a named list of variable definitions.", call. = FALSE)
  }
  .s4h_get_module()$Schema(variables)
}

#' Load a Harmonized Variable Schema from JSON
#' @param path Path to the schema JSON file.
#' @return Python `Schema` object.
#' @export
s4h_schema_from_json <- function(path) {
  .s4h_get_module()$Schema$from_json(path)
}

#' Tables Containing a Schema Variable
#' @param schema Python `Schema` object.
#' @param variable Variable name.
#' @return Character vector of table names.
#' @export
s4h_schema_levels <- function(schema, variable) {
  unlist(reticulate::py_to_r(schema$levels(variable)), use.names = FALSE)
}

#' Schema Variables in a Table
#' @param schema Python `Schema` object.
#' @param level Table name, such as `"households"` or `"persons"`.
#' @return Character vector of variable names.
#' @export
s4h_schema_variables_of <- function(schema, level) {
  unlist(reticulate::py_to_r(schema$variables_of(level)), use.names = FALSE)
}

#' Test Whether a Schema Variable Is Numeric
#' @param schema Python `Schema` object.
#' @param variable Variable name.
#' @return Logical scalar.
#' @export
s4h_schema_is_numeric <- function(schema, variable) {
  isTRUE(reticulate::py_to_r(schema$is_numeric(variable)))
}

#' Schema Universe for a Variable
#' @param schema Python `Schema` object.
#' @param variable Variable name.
#' @return Named list of column limits.
#' @export
s4h_schema_universe <- function(schema, variable) {
  reticulate::py_to_r(schema$universe(variable))
}

#' Code Labels for a Schema Variable
#' @param schema Python `Schema` object.
#' @param variable Variable name.
#' @return Named list mapping codes to labels.
#' @export
s4h_schema_labels <- function(schema, variable) {
  reticulate::py_to_r(schema$labels(variable))
}

#' Label of One Schema Code
#' @param schema Python `Schema` object.
#' @param variable Variable name.
#' @param code Code to label.
#' @return Character scalar.
#' @export
s4h_schema_label <- function(schema, variable, code) {
  as.character(reticulate::py_to_r(schema$label(variable, code)))
}

#' Valid Codes for a Schema Variable
#' @param schema Python `Schema` object.
#' @param variable Variable name.
#' @return Vector of valid codes.
#' @export
s4h_schema_valid_codes <- function(schema, variable) {
  unlist(reticulate::py_to_r(schema$valid_codes(variable)), use.names = FALSE)
}

#' Create a Schema Codebook
#' @param schema Python `Schema` object.
#' @param columns Optional named list of extra columns and their descriptions.
#' @return R data.frame.
#' @export
s4h_schema_codebook <- function(schema, columns = NULL) {
  reticulate::py_to_r(schema$codebook(columns = columns))
}
