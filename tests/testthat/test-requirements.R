test_that("py_require_tensorflow() requests compatible CPU packages", {
  requirements <- callr::r(function() {
    Sys.unsetenv("PY_REQUIRE_TENSORFLOW")
    Sys.setenv(RETICULATE_PYTHON = "managed")
    before <- reticulate::py_require()$packages
    library(tensorflow)
    loaded <- reticulate::py_require()$packages

    cpu <- function(os, machine) {
      testthat::local_mocked_bindings(
        Sys.info = function() c(sysname = os, machine = machine),
        .package = "base"
      )
      reticulate::py_require("numpy>=2", python_version = "3.13", action = "set")
      py_require_tensorflow(use_gpu = FALSE)
      reticulate::py_require()
    }
    list(
      before = before, loaded = loaded,
      windows = cpu("Windows", "x86_64"),
      arm = cpu("Linux", "aarch64"),
      x86 = cpu("Linux", "x86_64")
    )
  })

  deps <- c("numpy>=2", "numpy<2.6", "tensorboard")
  expect_identical(requirements$loaded, requirements$before)
  expect_identical(requirements$windows$python_version, "3.13")
  expect_setequal(requirements$windows$packages, c("tensorflow", deps))
  expect_setequal(requirements$arm$packages, c("tensorflow", deps))
  expect_setequal(requirements$x86$packages, c("tensorflow-cpu", deps))
})

test_that("install_tensorflow() requests packages and Python for the release", {
  requests <- callr::r(function() {
    requested <- NULL
    testthat::local_mocked_bindings(
      py_install = function(packages, python_version, ...) {
        requested <<- list(packages = packages, python = python_version)
      },
      .package = "reticulate"
    )
    install <- function(...) {
      tensorflow::install_tensorflow(
        ..., envname = tempfile(), cuda = FALSE, restart_session = FALSE
      )
      requested
    }
    list(
      default = install(),
      release = install(version = "release"),
      modern = install(version = ">=2.22"),
      major = install(version = "2.*"),
      cpu = install(version = "2.22.1-cpu", python_version = "3.13"),
      v220 = install(version = "2.20"),
      range = install(version = ">=2.20,<2.22"),
      restricted = install(version = ">= 2.21, < 2.22"),
      legacy = install(version = "<=2.14.0", python_version = "3.11"),
      bounded = install(version = ">=2.12,<2.18", python_version = "3.11"),
      equality = install(version = "== 2.16", python_version = "3.12"),
      v1 = install(version = "1", python_version = "3.7"),
      nightly = install(version = "nightly", python_version = "3.12")
    )
  })

  deps <- c("tensorboard", "numpy<2.6")
  expect_setequal(requests$default$packages, c("tensorflow==2.22.*", deps))
  expect_identical(requests$default$python, ">=3.10,<3.15")
  expect_setequal(requests$release$packages, c("tensorflow", deps))
  expect_identical(requests$release$python, ">=3.10,<3.15")
  expect_setequal(requests$modern$packages, c("tensorflow>=2.22", deps))
  expect_identical(requests$modern$python, ">=3.10,<3.15")
  expect_setequal(requests$major$packages, c("tensorflow==2.*", deps))
  expect_identical(requests$major$python, ">=3.9,<3.15")
  expect_setequal(requests$cpu$packages, c("tensorflow-cpu==2.22.1", deps))
  expect_identical(requests$cpu$python, "3.13")
  expect_setequal(requests$v220$packages, c("tensorflow==2.20.*", "numpy<2.6"))
  expect_identical(requests$v220$python, ">=3.9,<3.14")
  expect_setequal(requests$range$packages, c("tensorflow>=2.20,<2.22", deps))
  expect_identical(requests$range$python, ">=3.9,<3.14")
  expect_setequal(requests$restricted$packages, c("tensorflow>=2.21,<2.22", deps))
  expect_identical(requests$restricted$python, ">=3.10,<3.14")
  expect_setequal(requests$legacy$packages, c("tensorflow<=2.14.0", "numpy<2"))
  expect_setequal(requests$bounded$packages, c("tensorflow>=2.12,<2.18", "numpy<2"))
  expect_setequal(requests$equality$packages, c("tensorflow==2.16.*", "numpy<2"))
  expect_setequal(requests$v1$packages, c("tensorflow==1.*", "numpy<2"))
  expect_identical(requests$nightly$packages, "tf-nightly")
})

test_that("install_tensorflow() requires a persistent target", {
  local_mocked_bindings(
    py_available = function() TRUE,
    py_config = function() list(ephemeral = TRUE),
    virtualenv_remove = function(...) stop("Unexpected removal"),
    py_install = function(...) stop("Unexpected installation"),
    .package = "reticulate"
  )
  install <- function(...) tensorflow::install_tensorflow(envname = NULL, ...)
  expect_error(install(method = "virtualenv", new_env = TRUE), "envname")
  # Windows rejects every install after Python has initialized.
  if (.Platform$OS.type != "windows")
    expect_error(install(), "py_require_tensorflow")
})

test_that("both installers reserve CUDA 13 for compatible standalone installs", {
  requests <- callr::r(function() {
    Sys.unsetenv(c("UV_CONSTRAINT", "UV_OVERRIDE", "UV_EXCLUDE_NEWER", "UV_CONFIG_FILE",
                   "PIP_CONSTRAINT", "PIP_REQUIREMENT", "PIP_GROUP", "PIP_EDITABLE",
                   "PIP_REQUIREMENTS_FROM_SCRIPT", "PIP_UPLOADED_PRIOR_TO"))
    Sys.setenv(PY_REQUIRE_TENSORFLOW = "yes", PIP_CONFIG_FILE = "/dev/null", UV_NO_CONFIG = "1")
    reticulate::py_require("numpy", action = "set")
    linux <- Sys.info()
    linux[c("sysname", "machine")] <- c("Linux", "x86_64")
    cards <- "580.65.06, 7.5"
    starter <- "python"
    testthat::local_mocked_bindings(
      Sys.info = function() linux,
      system2 = function(command, args, ...) {
        if (identical(command, starter)) return(0L)
        if (command != "nvidia-smi") return(character())
        if (identical(args, "-L")) return("GPU 0: NVIDIA")
        cards
      },
      .package = "base"
    )
    library(tensorflow)
    requested <- NULL
    conda <- tempfile()
    config <- NULL
    testthat::local_mocked_bindings(
      virtualenv_starter = function(...) starter,
      py_discover_config = function(...) config,
      condaenv_exists = function(envname, ...) identical(envname, conda),
      py_install = function(packages, ..., pip_options = NULL) {
        requested <<- c(packages, pip_options)
      },
      .package = "reticulate"
    )
    install <- function(..., envname = tempfile()) {
      install_tensorflow(..., envname = envname, restart_session = FALSE)
      requested
    }
    managed <- function(packages = "numpy", env = NULL, use_gpu = NA) {
      if (length(env))
        withr::local_envvar(env)
      reticulate::py_require(packages, action = "set")
      py_require_tensorflow(use_gpu = use_gpu)
      reticulate::py_require()$packages
    }
    result <- list(
      to_cpu = tryCatch(py_require_tensorflow(use_gpu = FALSE), error = conditionMessage),
      loaded = reticulate::py_require()$packages,
      managed = managed(), installed = install(), venv = install(method = "virtualenv"),
      new_conda = install(method = "conda"), conda = install(envname = conda),
      older = install(version = "2.21"),
      extra = install(extra_packages = "tf-keras"),
      file = install(requirements = "requirements.txt"),
      quoted = install(version = "release", pip_options = shQuote("--constraint=pin file.txt")),
      pinned = managed("numpy==1.25.2"),
      tensorflow = managed("tensorflow==2.21.0"),
      cpu = managed("tensorflow_cpu==2.21.0"),
      to_gpu = tryCatch(managed("tensorflow_cpu==2.21.0", use_gpu = TRUE), error = conditionMessage),
      conditional = managed('tensorflow-cpu; sys_platform == "win32"'),
      constraint = managed(env = c(UV_CONSTRAINT = "pin.txt")),
      cutoff = managed(env = c(UV_EXCLUDE_NEWER = "2026-05-01"))
    )
    cards <- character()
    result$list_only <- managed()
    cards <- "575.57.08, 8.9"
    result$driver <- managed()
    cards <- c("580.65.06, 8.9", "580.65.06, 7.0")
    result$mixed <- install()
    cards <- "580.65.06, 7.5"

    starter <- NULL
    result$no_starter <- install()
    Sys.setenv(RETICULATE_VIRTUALENV_ROOT = tempdir())
    Sys.unsetenv("RETICULATE_PYTHON_ENV")
    venv <- file.path(tempdir(), "r-reticulate")
    site <- file.path(venv, "site-packages")
    testthat::local_mocked_bindings(run = function(...) list(stdout = site), .package = "processx")
    dir.create(site, recursive = TRUE)
    file.create(file.path(venv, "pyvenv.cfg"))
    result$existing <- install(envname = venv)
    result$fallback <- install(envname = NULL)

    config <- list(prefix = venv)
    selected <- function(project) {
      info <- file.path(site, paste0(project, "-2.22.1.dist-info"))
      dir.create(info)
      on.exit(unlink(info, recursive = TRUE))
      managed("pandas")
    }
    result$selected <- selected("tensorflow")
    result$selected_cpu <- selected("tensorflow_cpu")
    result$selected_cuda13 <- selected("tensorflow_cuda13")
    config <- NULL
    dir.create(file.path(site, "nvidia_cudnn_cu12-9.10.2.21.dist-info"))
    result$retained <- install(envname = venv)
    reticulate::py_require(exclude_newer = "2026-05-01")
    result$snapshot <- managed()

    starter <- "python"
    Sys.setenv(PIP_UPLOADED_PRIOR_TO = "2026-05-01")
    result$pip_cutoff <- install(version = "release")
    Sys.unsetenv(c("PIP_UPLOADED_PRIOR_TO", "PIP_CONFIG_FILE"))
    Sys.setenv(XDG_CONFIG_HOME = tempdir())
    dir.create(file.path(tempdir(), "pip"))
    writeLines(c("[install]", "constraint = pin.txt"), file.path(tempdir(), "pip", "pip.conf"))
    result$config <- install()
    result
  })

  deps <- c("tensorboard", "numpy<2.6")
  standard <- c("tensorflow[and-cuda]", deps)
  default <- c("tensorflow[and-cuda]==2.22.*", deps)
  gpu <- c(
    'tensorflow-cuda13[and-cuda]>=2.22; python_version >= "3.11" and python_version < "3.15"',
    'tensorflow[and-cuda]; python_version < "3.11" or python_version >= "3.15"'
  )
  expect_setequal(requests$loaded, c("numpy", standard))
  if (packageVersion("reticulate") >= "1.44")
    expect_setequal(requests$managed, c("numpy", gpu, deps))
  else
    expect_setequal(requests$managed, c("numpy", standard))
  expect_setequal(requests$selected, c("pandas", standard))
  expect_setequal(requests$selected_cpu, c("pandas", "tensorflow-cpu", deps))
  expect_setequal(requests$selected_cuda13, c("pandas", "tensorflow-cuda13[and-cuda]", deps))
  expect_setequal(requests$installed, c(shQuote(sub("(>=2\\.22)?;", "==2.22.*;", gpu)), deps))
  expect_setequal(requests$venv, requests$installed)
  expect_setequal(requests$existing, requests$installed)
  expect_setequal(requests$fallback, requests$installed)
  expect_setequal(requests$older, c("tensorflow[and-cuda]==2.21.*", deps))
  expect_setequal(requests$extra, c(default, "tf-keras"))
  expect_setequal(requests$quoted, c(standard, shQuote("--constraint=pin file.txt")))
  expect_setequal(requests$pinned, c("numpy==1.25.2", standard))
  expect_setequal(requests$tensorflow, c("tensorflow==2.21.0", standard))
  expect_setequal(requests$cpu, c("tensorflow_cpu==2.21.0", deps))
  expect_match(requests$to_gpu, "fresh environment")
  expect_match(requests$to_cpu, "CUDA dependencies have already been requested")
  expect_setequal(requests$conditional, c('tensorflow-cpu; sys_platform == "win32"', standard))
  expect_setequal(requests$pip_cutoff, standard)
  for (name in c("no_starter", "new_conda", "conda", "retained", "mixed", "file", "config"))
    expect_setequal(requests[[name]], default)
  for (name in c("constraint", "cutoff", "snapshot", "driver", "list_only"))
    expect_setequal(requests[[name]], c("numpy", standard))
})
