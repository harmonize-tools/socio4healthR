# R wrappers for socio4health.Survey and s4h_load_surveys

#' Define One Survey
#'
#' `s4h_load_surveys()` is the usual entry point for JSON definitions. This
#' constructor accepts the same fields as Python `Survey` (socio4health 1.1.0,
#' GitHub main). `derive_from_rules` needs socio4health from GitHub main.
#'
#' @param name,country Survey and country codes.
#' @param years Survey years.
#' @param parts List of input part definitions.
#' @param reader Named list of `Extractor` arguments.
#' @param column_mapping,value_mapping Mapping file names.
#' @param household_key,person_key Lists of alternative key column vectors.
#' @param group_col Administrative unit column.
#' @param factor,person_factor Optional weight definitions.
#' @param file_groups,unify_columns,keep_rows,keep_rows_any,fill_missing,derive_from_flags,derive_from_rules,map_columns,relative_weight_years,notes Optional survey rules.
#' @param periods_per_year Samples expanded to a full year.
#' @param vertical_merge Stack similar input tables.
#' @param row_ids_without_key Add row IDs to tables without a key.
#' @param data_root Root directory for survey data.
#' @param mappings_dir Directory for mapping files.
#' @return Python `Survey` object.
#' @export
s4h_survey <- function(name, country, years, parts, reader, column_mapping,
                       value_mapping, household_key, person_key,
                       group_col = "ADMIN_DIVISION", factor = NULL,
                       person_factor = NULL, file_groups = NULL,
                       unify_columns = NULL, periods_per_year = 1L,
                       vertical_merge = TRUE, keep_rows = NULL,
                       keep_rows_any = NULL, fill_missing = NULL,
                       derive_from_flags = NULL, derive_from_rules = NULL,
                       map_columns = NULL,
                       row_ids_without_key = FALSE,
                       relative_weight_years = NULL, notes = NULL,
                       data_root = ".", mappings_dir = ".") {
  args <- list(
    name = name, country = country, years = as.list(as.integer(years)),
    parts = parts, reader = reader, column_mapping = column_mapping,
    value_mapping = value_mapping,
    household_key = lapply(household_key, as.list),
    person_key = lapply(person_key, as.list),
    group_col = group_col, periods_per_year = as.integer(periods_per_year),
    vertical_merge = vertical_merge, row_ids_without_key = row_ids_without_key,
    data_root = data_root, mappings_dir = mappings_dir
  )
  optional <- list(
    factor = factor, person_factor = person_factor, file_groups = file_groups,
    unify_columns = if (is.null(unify_columns)) NULL else as.list(unify_columns),
    keep_rows = keep_rows, keep_rows_any = keep_rows_any,
    fill_missing = fill_missing, derive_from_flags = derive_from_flags,
    derive_from_rules = if (!is.null(derive_from_rules)) {
      if (!is.list(derive_from_rules) || is.null(names(derive_from_rules))) {
        stop("`derive_from_rules` must be a named list of rule lists.",
             call. = FALSE)
      }
      lapply(derive_from_rules, .s4h_as_py_rules, arg = "derive_from_rules")
    },
    map_columns = map_columns,
    relative_weight_years = relative_weight_years, notes = notes
  )
  args <- c(args, optional[!vapply(optional, is.null, logical(1))])
  do.call(.s4h_get_module()$Survey, args)
}

#' Load Survey Definitions from JSON
#' @param path Survey definition JSON file.
#' @param data_root Root directory for survey data.
#' @return Named list of Python `Survey` objects.
#' @export
s4h_load_surveys <- function(path, data_root) {
  reticulate::py_to_r(.s4h_get_module()$s4h_load_surveys(path, data_root))
}

#' Read a Survey Mapping JSON File
#' @param survey Python `Survey` object.
#' @param path File path relative to the survey's mapping directory.
#' @return Named list.
#' @export
s4h_survey_read_json <- function(survey, path) {
  reticulate::py_to_r(survey$read_json(path))
}

#' Survey Column Mapping for a Year
#' @param survey Python `Survey` object.
#' @param year Survey year.
#' @return Named list of raw and harmonized columns.
#' @export
s4h_survey_column_map <- function(survey, year) {
  reticulate::py_to_r(survey$column_map(as.integer(year)))
}

#' Survey Value Mapping for a Year
#' @param survey Python `Survey` object.
#' @param year Survey year.
#' @return Named list of value mappings.
#' @export
s4h_survey_value_map <- function(survey, year) {
  reticulate::py_to_r(survey$value_map(as.integer(year)))
}

#' Raw Columns Needed for a Survey Year
#' @param survey Python `Survey` object.
#' @param year Survey year.
#' @return Character vector of column names.
#' @export
s4h_survey_raw_columns <- function(survey, year) {
  unlist(reticulate::py_to_r(survey$raw_columns(as.integer(year))), use.names = FALSE)
}

#' Locate the IBGE Dictionary for a Survey Part
#' @param survey Python `Survey` object.
#' @param part Part definition, as a named list.
#' @param year Survey year.
#' @return File path.
#' @export
s4h_survey_ibge_dictionary <- function(survey, part, year) {
  reticulate::py_str(survey$ibge_dictionary(part, as.integer(year)))
}

#' Survey Weight Type for a Table and Year
#' @param survey Python `Survey` object.
#' @param level Table level.
#' @param year Survey year.
#' @return `"relative"` or `"expansion"`.
#' @export
s4h_survey_weight_type <- function(survey, level, year) {
  as.character(reticulate::py_to_r(survey$weight_type(level, as.integer(year))))
}

#' Files That Affect Survey Results
#' @param survey Python `Survey` object.
#' @return Character vector of paths.
#' @export
s4h_survey_input_files <- function(survey) {
  vapply(reticulate::iterate(survey$input_files(), simplify = FALSE),
         reticulate::py_str, character(1))
}

#' Survey Rules Without Paths or Notes
#' @param survey Python `Survey` object.
#' @return Named list.
#' @export
s4h_survey_rules <- function(survey) {
  reticulate::py_to_r(survey$rules())
}
