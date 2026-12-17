test_that("the Intel profile is restricted to Intel macOS and keeps all features", {
  withr::local_envvar(S4H_SOCIO4HEALTH_VERSION = NA)
  expect_true(.s4h_is_macos_intel("Darwin", "x86_64"))
  expect_false(.s4h_is_macos_intel("Darwin", "aarch64"))
  expect_false(.s4h_is_macos_intel("Darwin", "arm64"))
  expect_false(.s4h_is_macos_intel("Windows", "x86_64"))
  expect_false(.s4h_is_macos_intel("Linux", "x86_64"))
  profile <- .s4h_python_requirements("Darwin", "x86_64")
  expect_equal(profile$python_version, "==3.12.*")
  expect_equal(profile$packages, c(
    "socio4health==1.1.2", "socio4health-core==1.1.2",
    "Scrapy==2.14.1", "Twisted==24.11.0", "pandas>=2,<3",
    "numpy==1.26.4", "pyarrow==25.0.1", "transformers==4.57.6",
    "sentencepiece==0.2.2",
    "torch==2.2.2", "torchvision==0.17.2", "torchaudio==2.2.2",
    "cryptography==48.0.1", "pyOpenSSL==26.2.0",
    "geopandas==1.1.1", "pyproj==3.8.0"
  ))
  defaults <- .s4h_python_requirements("Windows", "x86_64")
  expect_identical(.s4h_python_requirements("Darwin", "arm64"), defaults)
  expect_identical(.s4h_python_requirements("Linux", "x86_64"), defaults)
})

test_that("the Intel profile is forwarded without initializing Python", {
  profile <- .s4h_python_requirements("Darwin", "x86_64")
  captured <- NULL
  local_mocked_bindings(.s4h_python_requirements = function() profile)
  local_mocked_bindings(py_require = function(packages, python_version) {
    captured <<- list(packages = packages, python_version = python_version)
  }, .package = "reticulate")
  .s4h_declare_python_requirements()
  expect_identical(captured, profile)
})

test_that("safe translation requests only the pinned safetensors snapshot", {
  directory <- tempfile("s4h-model-")
  dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  captured <- NULL
  hub <- list(snapshot_download = function(...) {
    captured <<- list(...)
    directory
  })
  local_mocked_bindings(.s4h_get_module = function(module) {
    expect_identical(module, "huggingface_hub")
    hub
  })
  local_mocked_bindings(py_to_r = identity, .package = "reticulate")
  expect_error(.s4h_safe_translation_model(), "refusing to load .bin")
  file.create(file.path(directory, "model.safetensors"))
  expect_identical(.s4h_safe_translation_model(), directory)
  expect_identical(captured$repo_id, "Helsinki-NLP/opus-mt-ROMANCE-en")
  expect_identical(captured$revision, "ddfee805aaa57f4bd198f88e8832ba2b012f9ae2")
  expect_identical(captured$allow_patterns, list("*.json", "*.spm", "model.safetensors"))
})

test_that("safe model loading requires local safetensors and uses the CPU", {
  tokenizer <- list(name = "tokenizer")
  moved <- evaluated <- FALSE
  model <- list(to = function(device) {
    expect_identical(device, "cpu")
    moved <<- TRUE
  }, eval = function() evaluated <<- TRUE)
  torch <- list(device = function(name) name)
  transformers <- list(
    AutoTokenizer = list(from_pretrained = function(path, local_files_only) {
      expect_identical(path, "snapshot")
      expect_true(local_files_only)
      tokenizer
    }),
    AutoModelForSeq2SeqLM = list(from_pretrained = function(path, local_files_only, use_safetensors) {
      expect_identical(path, "snapshot")
      expect_true(local_files_only)
      expect_true(use_safetensors)
      model
    })
  )
  local_mocked_bindings(.s4h_get_module = function(module) {
    switch(module, torch = torch, transformers = transformers)
  })
  local_mocked_bindings(tuple = function(..., convert) {
    expect_false(convert)
    list(...)
  }, .package = "reticulate")
  runtime <- .s4h_load_safe_translation("snapshot")
  expect_true(moved)
  expect_true(evaluated)
  expect_identical(runtime, list(torch, tokenizer, model, "cpu"))
})

test_that("Intel translation initializes the upstream cache only once", {
  utils <- new.env(parent = emptyenv())
  utils$`_TRANSLATION_MODEL_NAME` <- "Helsinki-NLP/opus-mt-ROMANCE-en"
  utils$`_translation_runtime` <- NULL
  calls <- 0L
  local_mocked_bindings(
    .s4h_is_macos_intel = function(...) TRUE,
    .s4h_safe_translation_model = function() "snapshot",
    .s4h_load_safe_translation = function(path) {
      expect_identical(path, "snapshot")
      calls <<- calls + 1L
      list("safe runtime")
    }
  )
  local_mocked_bindings(
    py_has_attr = function(x, name) exists(name, envir = x, inherits = FALSE),
    py_get_attr = function(x, name) get(name, envir = x),
    py_set_attr = function(x, name, value) assign(name, value, envir = x),
    py_to_r = identity,
    .package = "reticulate"
  )
  .s4h_prepare_translation(utils)
  .s4h_prepare_translation(utils)
  expect_identical(calls, 1L)
  expect_identical(utils$`_translation_runtime`, list("safe runtime"))
  expect_identical(utils$`_TRANSLATION_MODEL_NAME`, "Helsinki-NLP/opus-mt-ROMANCE-en")

  utils$`_translation_runtime` <- NULL
  local_mocked_bindings(.s4h_load_safe_translation = function(path) stop("load failed"))
  expect_error(.s4h_prepare_translation(utils), "load failed")
  expect_null(utils$`_translation_runtime`)
  rm("_translation_runtime", envir = utils)
  expect_error(.s4h_prepare_translation(utils), "not compatible")
})

test_that("Windows and Apple Silicon translation do not use the Intel loader", {
  local_mocked_bindings(
    .s4h_is_macos_intel = function(...) FALSE,
    .s4h_safe_translation_model = function() stop("unexpected download")
  )
  expect_null(.s4h_prepare_translation(NULL))
})
