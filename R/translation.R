.s4h_safe_translation_model <- function() {
  hub <- .s4h_get_module("huggingface_hub")
  path <- reticulate::py_to_r(hub$snapshot_download(
    repo_id = "Helsinki-NLP/opus-mt-ROMANCE-en",
    revision = "ddfee805aaa57f4bd198f88e8832ba2b012f9ae2",
    allow_patterns = list("*.json", "*.spm", "model.safetensors")
  ))
  if (!is.character(path) || length(path) != 1L || is.na(path) ||
      !file.exists(file.path(path, "model.safetensors"))) {
    stop("The translation snapshot does not contain model.safetensors; refusing to load .bin weights.",
         call. = FALSE)
  }
  path
}

.s4h_load_safe_translation <- function(path) {
  torch <- .s4h_get_module("torch")
  transformers <- .s4h_get_module("transformers")
  tokenizer <- transformers$AutoTokenizer$from_pretrained(
    path, local_files_only = TRUE
  )
  model <- transformers$AutoModelForSeq2SeqLM$from_pretrained(
    path, local_files_only = TRUE, use_safetensors = TRUE
  )
  device <- torch$device("cpu")
  model$to(device)
  model$eval()
  reticulate::tuple(torch, tokenizer, model, device, convert = FALSE)
}

.s4h_prepare_translation <- function(utils_mod) {
  if (!.s4h_is_macos_intel()) return(invisible(NULL))

  # Populate the upstream cache without replacing its translation algorithm.
  required <- c("_TRANSLATION_MODEL_NAME", "_translation_runtime")
  if (!all(vapply(required, function(name) {
    reticulate::py_has_attr(utils_mod, name)
  }, logical(1)))) {
    stop("The installed socio4health translation loader is not compatible with the Mac Intel profile.",
         call. = FALSE)
  }
  runtime <- reticulate::py_get_attr(utils_mod, "_translation_runtime")
  if (!is.null(runtime) && !inherits(runtime, "python.builtin.NoneType")) {
    return(invisible(NULL))
  }
  model_name <- reticulate::py_to_r(
    reticulate::py_get_attr(utils_mod, "_TRANSLATION_MODEL_NAME")
  )
  if (!identical(model_name, "Helsinki-NLP/opus-mt-ROMANCE-en")) {
    stop("The Mac Intel translation profile requires Helsinki-NLP/opus-mt-ROMANCE-en.",
         call. = FALSE)
  }
  runtime <- .s4h_load_safe_translation(.s4h_safe_translation_model())
  reticulate::py_set_attr(utils_mod, "_translation_runtime", runtime)
  invisible(NULL)
}
