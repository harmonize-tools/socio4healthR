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

test_that("s4h_code_from_rules validates rules before invoking Python", {
  local_mocked_bindings(.s4h_get_module = function(name) stop("called Python"),
                        .package = "socio4healthR")
  df <- data.frame(A = 1)
  expect_error(s4h_code_from_rules(df, "x", "T"), "non-empty unnamed list")
  expect_error(s4h_code_from_rules(df, list(), "T"), "non-empty unnamed list")
  expect_error(s4h_code_from_rules(df, list(list(code = 1)), "T"), "`when`")
  expect_error(s4h_code_from_rules(df, list(list(when = list(1), code = 1)), "T"),
               "`when`")
  expect_error(s4h_code_from_rules(df, list(list(when = list(A = 1))), "T"),
               "single `code`")
  expect_error(s4h_code_from_rules(df, list(list(when = list(A = 1), code = 1)),
                                   c("T", "U")), "single column name")
})

test_that("s4h_code_from_rules sends codes as lists and target to Python", {
  captured <- new.env(parent = emptyenv())
  module <- list(s4h_code_from_rules = function(df, rules, target) {
    captured$rules <- rules
    captured$target <- target
    df
  })
  local_mocked_bindings(.s4h_get_module = function(name) module,
                        .package = "socio4healthR")
  local_mocked_bindings(py_to_r = identity, .package = "reticulate")

  rules <- list(list(when = list(P3042 = 3, P3042S1 = 5), code = 2),
                list(when = list(P3042 = 1:3), code = 1))
  s4h_code_from_rules(data.frame(P3042 = 1), rules, "EDU")
  expect_equal(captured$target, "EDU")
  # Whole-number doubles go as integers so Python's str() gives "3", not "3.0"
  expect_identical(captured$rules[[1L]]$when,
                   list(P3042 = list(3L), P3042S1 = list(5L)))
  expect_identical(captured$rules[[2L]]$when$P3042, list(1L, 2L, 3L))
  expect_identical(captured$rules[[1L]]$code, 2L)
  expect_identical(captured$rules[[2L]]$code, 1L)
})

test_that("s4h_code_from_rules explains when Python lacks the function", {
  local_mocked_bindings(.s4h_get_module = function(name) list(),
                        .package = "socio4healthR")
  expect_error(
    s4h_code_from_rules(data.frame(A = 1),
                        list(list(when = list(A = 1), code = 1)), "T"),
    "GitHub main"
  )
})

test_that("s4h_survey forwards derive_from_rules only when given", {
  captured <- new.env(parent = emptyenv())
  module <- list(Survey = function(...) {
    captured$args <- list(...)
    "survey"
  })
  local_mocked_bindings(.s4h_get_module = function(name) module,
                        .package = "socio4healthR")
  base <- list(name = "GEIH", country = "COL", years = 2021, parts = list(),
               reader = list(), column_mapping = "c.json",
               value_mapping = "v.json", household_key = list("H"),
               person_key = list(c("H", "P")))

  do.call(s4h_survey, base)
  expect_false("derive_from_rules" %in% names(captured$args))

  rules <- list(P3042C = list(list(when = list(P3043 = 4:5), code = 4)))
  do.call(s4h_survey, c(base, list(derive_from_rules = rules)))
  expect_equal(captured$args$derive_from_rules$P3042C[[1L]]$when$P3043,
               list(4L, 5L))

  expect_error(do.call(s4h_survey, c(base, list(derive_from_rules = list(1)))),
               "named list")
})
