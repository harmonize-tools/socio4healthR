# R wrappers for socio4health.utils.extractor_utils

#' Parse an IBGE Fixed-Width Layout
#' @param dictionary Path to an Excel dictionary or an R/pandas DataFrame.
#' @param variables Optional variable codes to retain.
#' @return List with `colnames` and zero-based `colspecs`.
#' @export
s4h_parse_ibge_layout <- function(dictionary, variables = NULL) {
  result <- .s4h_get_module("socio4health.utils.extractor_utils")$
    s4h_parse_ibge_layout(
      dictionary,
      variables = if (is.null(variables)) NULL else as.list(variables)
    )
  parts <- reticulate::py_to_r(result)
  list(colnames = unlist(parts[[1L]], use.names = FALSE),
       colspecs = parts[[2L]])
}

#' Run the Standard Web Spider
#' @param url Starting URL.
#' @param depth Maximum crawl depth.
#' @param down_ext File extensions to find.
#' @param key_words Keywords to filter links.
#' @return Logical indicating spider success.
#' @export
s4h_run_standard_spider <- function(url, depth = 0L, down_ext,
                                    key_words = character()) {
  result <- .s4h_get_module("socio4health.utils.extractor_utils")$
    run_standard_spider(url, as.integer(depth), as.list(down_ext),
                        as.list(key_words))
  isTRUE(reticulate::py_to_r(result))
}

#' Download One File with Retry and Progress Support
#' @param url File URL.
#' @param filename Output file name.
#' @param download_dir Output directory.
#' @param on_progress Optional R callback receiving bytes done and total.
#' @param retries Number of download attempts.
#' @param timeout Connect and read timeouts in seconds.
#' @return Downloaded file path, or `NULL` on failure.
#' @export
s4h_download_request <- function(url, filename, download_dir,
                                 on_progress = NULL, retries = 3L,
                                 timeout = c(15, 60)) {
  if (!is.numeric(timeout) || length(timeout) != 2L ||
      anyNA(timeout) || any(!is.finite(timeout)) || any(timeout <= 0)) {
    stop("`timeout` must contain positive connect and read timeouts.", call. = FALSE)
  }
  dir.create(download_dir, recursive = TRUE, showWarnings = FALSE)
  result <- .s4h_get_module("socio4health.utils.extractor_utils")$
    download_request(
      url, filename, download_dir, on_progress = on_progress,
      retries = as.integer(retries),
      timeout = reticulate::tuple(timeout[[1L]], timeout[[2L]], convert = FALSE)
    )
  reticulate::py_to_r(result)
}

#' Extract Selected Files from an Archive
#' @param input_archive Archive path.
#' @param target_directory Output directory.
#' @param down_ext File extensions to extract.
#' @param current_depth Current nesting depth.
#' @param max_depth Maximum nesting depth.
#' @return Character vector of extracted file paths.
#' @export
s4h_compressed2files <- function(input_archive, target_directory, down_ext,
                                 current_depth = 0L, max_depth = 5L) {
  result <- .s4h_get_module("socio4health.utils.extractor_utils")$
    compressed2files(
      input_archive, target_directory, as.list(down_ext),
      current_depth = as.integer(current_depth), max_depth = as.integer(max_depth)
    )
  vapply(reticulate::iterate(result, simplify = FALSE),
         function(path) as.character(reticulate::py_to_r(path)), character(1))
}
