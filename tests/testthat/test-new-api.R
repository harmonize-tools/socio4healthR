test_that("new wrappers reject invalid arguments before invoking Python", {
  expect_error(s4h_schema(list(list(TYPE = "numeric"))), "named list")
  expect_error(s4h_export(data.frame(x = 1), ""), "non-empty path")
  expect_error(s4h_export(data.frame(x = 1), "out", format = "invalid"), "arg")
  expect_error(s4h_get_column_mapping_enum("missing"), "CATEGORY")
  expect_error(s4h_build_records(NULL, NULL, "out", workers = 2L),
               "must be 1")
  expect_error(s4h_download_request("url", "file", tempdir(),
                                    timeout = c(10, -1)), "positive")
})

test_that("low-level extractor wrappers pass Python sequence and tuple types", {
  captured <- new.env(parent = emptyenv())
  module <- list(
    run_standard_spider = function(url, depth, down_ext, key_words) {
      captured$spider <- list(url, depth, down_ext, key_words)
      TRUE
    },
    download_request = function(url, filename, download_dir, on_progress,
                                retries, timeout) {
      captured$download <- list(url, filename, download_dir, retries, timeout)
      file.path(download_dir, filename)
    }
  )
  local_mocked_bindings(.s4h_get_module = function(name) module,
                        .package = "socio4healthR")
  local_mocked_bindings(py_to_r = identity,
                        tuple = function(..., convert) list(...),
                        .package = "reticulate")

  expect_true(s4h_run_standard_spider("https://example.org", 1L, ".csv", "survey"))
  expect_equal(captured$spider[[3L]], list(".csv"))
  expect_equal(captured$spider[[4L]], list("survey"))

  directory <- tempfile("s4h-download-")
  path <- s4h_download_request("https://example.org/file.csv", "file.csv",
                               directory, timeout = c(5, 30))
  expect_equal(path, file.path(directory, "file.csv"))
  expect_true(dir.exists(directory))
  expect_equal(captured$download[[5L]], list(5, 30))
  unlink(directory, recursive = TRUE)
})
