#' Set socio4health Python Log Level
#' @param level Logging level, such as `"DEBUG"`, `"INFO"`, `"WARNING"`,
#'   or `"ERROR"`, or its numeric Python logging value.
#' @return Invisibly returns `NULL`.
#' @export
s4h_set_log_level <- function(level) {
  if (!(is.character(level) && length(level) == 1L && !is.na(level)) &&
      !(is.numeric(level) && length(level) == 1L && !is.na(level))) {
    stop("`level` must be one logging level or numeric value.", call. = FALSE)
  }
  .s4h_get_module()$s4h_set_log_level(level)
  invisible(NULL)
}
