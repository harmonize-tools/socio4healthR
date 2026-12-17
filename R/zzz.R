.s4h_modules <- new.env(parent = emptyenv())
# Version of the socio4health Python package that socio4healthR installs and
# accepts. Set the S4H_SOCIO4HEALTH_VERSION environment variable (e.g. in
# .Renviron) before loading socio4healthR to use another release.
.s4h_default_python_version <- "1.1.2"

.s4h_python_version <- function() {
  version <- trimws(Sys.getenv("S4H_SOCIO4HEALTH_VERSION", ""))
  if (!nzchar(version)) {
    return(.s4h_default_python_version)
  }
  if (!grepl("^[0-9]+(\\.[0-9]+)*$", version)) {
    stop(
      "S4H_SOCIO4HEALTH_VERSION must be a release number such as \"",
      .s4h_default_python_version, "\", not \"", version, "\".",
      call. = FALSE
    )
  }
  version
}

.s4h_prefer_managed_python <- function() {
  if (!isTRUE(getOption("socio4healthR.use_managed_python", TRUE)) ||
      reticulate::py_available(initialize = FALSE)) {
    return(invisible(NULL))
  }

  Sys.unsetenv("RETICULATE_PYTHON_ENV")
  Sys.setenv(
    RETICULATE_PYTHON = "managed",
    RETICULATE_USE_MANAGED_VENV = "yes"
  )
  invisible(NULL)
}

.s4h_is_macos_intel <- function(sysname = Sys.info()[["sysname"]],
                                arch = R.version$arch) {
  identical(sysname, "Darwin") && arch %in% c("x86_64", "amd64")
}

.s4h_python_requirements <- function(sysname = Sys.info()[["sysname"]],
                                     arch = R.version$arch) {
  socio4health <- paste0(c("socio4health==", "socio4health-core=="),
                         .s4h_python_version())
  if (.s4h_is_macos_intel(sysname, arch)) {
    return(list(
      packages = c(
        socio4health,
        "Scrapy==2.14.1", "Twisted==24.11.0", "pandas>=2,<3",
        "numpy==1.26.4", "pyarrow==25.0.1", "transformers==4.57.6",
        "sentencepiece==0.2.2",
        "torch==2.2.2", "torchvision==0.17.2", "torchaudio==2.2.2",
        "cryptography==48.0.1", "pyOpenSSL==26.2.0",
        "geopandas==1.1.1", "pyproj==3.8.0"
      ),
      python_version = "==3.12.*"
    ))
  }

  list(
    packages = c(
      socio4health,
      "pandas>=2,<3",
      "torch==2.8.0; sys_platform == 'win32'",
      "torchvision==0.23.0; sys_platform == 'win32'",
      "torchaudio==2.8.0; sys_platform == 'win32'"
    ),
    python_version = ">=3.10,<3.14"
  )
}

.s4h_declare_python_requirements <- function() {
  requirements <- .s4h_python_requirements()
  reticulate::py_require(
    packages = requirements$packages,
    python_version = requirements$python_version
  )
}

.s4h_get_module <- function(module = "socio4health") {
  if (module != "socio4health") {
    .s4h_get_module("socio4health")
  }
  if (exists(module, envir = .s4h_modules, inherits = FALSE)) {
    return(get(module, envir = .s4h_modules, inherits = FALSE))
  }

  imported <- tryCatch(
    reticulate::import(module, delay_load = FALSE, convert = FALSE),
    error = function(e) {
      stop(
        "Could not load the Python module '", module, "'.\n",
        "socio4healthR declares and installs its Python requirements automatically, ",
        "unless Python was already initialized or managed Python was disabled.\n",
        "Original error: ", conditionMessage(e),
        call. = FALSE
      )
    }
  )

  if (module == "socio4health") {
    installed_version <- tryCatch(
      as.character(reticulate::py_to_r(imported$`__version__`)),
      error = function(e) character()
    )
    if (length(installed_version) != 1L || is.na(installed_version)) {
      installed_version <- "unknown"
    }
    required_version <- .s4h_python_version()
    if (!identical(installed_version, required_version)) {
      stop(
        "socio4healthR requires socio4health Python ", required_version,
        "; the active Python environment has ", installed_version,
        ". Restart R and use the managed Python environment, install the required version in the selected environment, ",
        "or set S4H_SOCIO4HEALTH_VERSION to the installed version before loading socio4healthR.",
        call. = FALSE
      )
    }
  }
  assign(module, imported, envir = .s4h_modules)
  imported
}

.s4h_check_python <- function(initialize = FALSE) {
  if (isTRUE(initialize)) {
    .s4h_get_module()
  }

  initialized <- reticulate::py_available(initialize = FALSE)
  requirements <- reticulate::py_require()

  if (!initialized) {
    return(list(
      python_initialized = FALSE,
      python_available = FALSE,
      socio4health_available = NA,
      requirements = requirements,
      message = paste(
        "Python has not been initialized.",
        "The managed environment will be provisioned automatically on first use."
      )
    ))
  }

  list(
    python_initialized = TRUE,
    python_available = TRUE,
    socio4health_available = reticulate::py_module_available("socio4health"),
    python_version = as.character(reticulate::py_version()),
    python_executable = reticulate::py_exe(),
    requirements = requirements
  )
}

#' Check Python Environment Status
#'
#' Reports the active Python configuration and the requirements declared by
#' socio4healthR. By default this function does not initialize Python or
#' download dependencies.
#'
#' socio4healthR requires a specific release of the socio4health Python
#' package (1.1.2 by default). To use another release, set the
#' `S4H_SOCIO4HEALTH_VERSION` environment variable (e.g.
#' `S4H_SOCIO4HEALTH_VERSION=1.2.0` in `.Renviron`) before loading
#' socio4healthR.
#'
#' @param initialize Logical. If `TRUE`, initialize the managed Python
#'   environment and install missing requirements before reporting its status.
#'
#' @return Invisibly returns a list with environment information.
#'
#' @examples
#' s4h_check_env()
#' \dontrun{
#' # Provision the complete Python environment immediately.
#' s4h_check_env(initialize = TRUE)
#' }
#'
#' @export
s4h_check_env <- function(initialize = FALSE) {
  if (!is.logical(initialize) || length(initialize) != 1L || is.na(initialize)) {
    stop("`initialize` must be TRUE or FALSE.", call. = FALSE)
  }

  check_result <- .s4h_check_python(initialize = initialize)

  cat("Python environment status:\n")
  cat("--------------------------\n")

  if (!check_result$python_initialized) {
    cat(check_result$message, "\n")
    cat("Run `s4h_check_env(initialize = TRUE)` to provision it now.\n")
  } else {
    cat("Python is initialized\n")
    cat("  Version: ", check_result$python_version, "\n", sep = "")
    cat("  Executable: ", check_result$python_executable, "\n", sep = "")
    cat(
      "  socio4health: ",
      if (isTRUE(check_result$socio4health_available)) "available" else "not available",
      "\n",
      sep = ""
    )
  }

  invisible(check_result)
}

.onLoad <- function(libname, pkgname) {
  .s4h_prefer_managed_python()
  .s4h_declare_python_requirements()
}
