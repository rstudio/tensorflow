detect_cuda <- function(use_gpu) {
  if (isFALSE(use_gpu))
    return(0L)
  if (!is_linux())
    return(if (isTRUE(use_gpu)) 12L else 0L)

  query <- function(command, args = character()) {
    tryCatch(system2(command, args, stdout = TRUE, stderr = FALSE),
             warning = function(w) character(), error = function(e) character())
  }
  rows <- query("nvidia-smi", c("--query-gpu=driver_version,compute_cap",
                                "--format=csv,noheader,nounits"))
  cards <- strsplit(trimws(rows), ", *")
  if (length(cards) && all(lengths(cards) == 2L)) {
    cards <- do.call(rbind, cards)
    driver <- numeric_version(cards[, 1L], strict = FALSE)
    capability <- numeric_version(cards[, 2L], strict = FALSE)
    # CUDA 13 requires an R580 driver and the wheel starts at sm_75.
    if (Sys.info()[["machine"]] == "x86_64" &&
        isTRUE(all(driver >= "580" & capability >= "7.5")))
      return(13L)
    return(12L)
  }

  # Older drivers may only support listing GPUs. WSL may lack lspci.
  if (isTRUE(use_gpu) || any(grepl("nvidia", query("lspci"), ignore.case = TRUE)) ||
      any(grepl("^GPU [0-9]: ", query("nvidia-smi", "-L"))))
    return(12L)
  0L
}


# Configuration files can add requirements or change the release cutoff.
# Keep the standard project name without parsing pip or uv configuration.
has_custom_requirements <- function(installer, target = NULL) {
  home <- Sys.getenv("HOME", "~")
  user <- Sys.getenv("XDG_CONFIG_HOME")
  dirs <- Sys.getenv("XDG_CONFIG_DIRS")
  xdg <- c(if (nzchar(user)) user else file.path(home, ".config"),
           if (nzchar(dirs)) strsplit(dirs, ":", fixed = TRUE)[[1L]] else "/etc/xdg")
  if (installer == "pip") {
    vars <- c("PIP_CONSTRAINT", "PIP_REQUIREMENT", "PIP_REQUIREMENTS_FROM_SCRIPT",
              "PIP_GROUP", "PIP_EDITABLE", "PIP_UPLOADED_PRIOR_TO")
    roots <- c("/etc", file.path(xdg, "pip"), file.path(home, ".pip"),
               if (!is.null(target)) dirname(target$bin))
    config <- Sys.getenv("PIP_CONFIG_FILE")
    configured <- if (nzchar(config)) config != "/dev/null" else
      any(file.exists(file.path(roots, "pip.conf")))
  } else {
    vars <- c("UV_CONSTRAINT", "UV_OVERRIDE", "UV_EXCLUDE_NEWER", "UV_CONFIG_FILE")
    configured <- !tolower(Sys.getenv("UV_NO_CONFIG")) %in% c("1", "true", "yes", "on") &&
      any(file.exists(file.path(c(xdg, "/etc"), "uv", "uv.toml")))
  }
  configured || any(nzchar(Sys.getenv(vars)))
}


# Let uv or pip evaluate the actual interpreter, including Python 3.10.
cuda13_wheels <- function(standard = "tensorflow[and-cuda]") {
  cu13 <- sub("^tensorflow", "tensorflow-cuda13", standard)
  # Earlier CUDA 13 distributions on PyPI were reservation stubs.
  if (standard == "tensorflow[and-cuda]")
    cu13 <- paste0(cu13, ">=2.22")
  c(
    paste0(cu13, '; python_version >= "3.11" and python_version < "3.15"'),
    paste0(standard, '; python_version < "3.11" or python_version >= "3.15"')
  )
}


# Only the resolver knows which user-supplied environment markers apply.
requirement_names <- function(packages) {
  projects <- sub("[^a-z0-9._-].*", "", tolower(trimws(packages)))
  projects[grepl(";", packages, fixed = TRUE)] <- ""
  gsub("[-._]+", "-", projects)
}


# The two distributions install the same tensorflow module. Only change
# names for a standalone install, never for another package's dependencies.
tensorflow_wheels <- function(package, cuda, existing, standalone) {
  projects <- requirement_names(existing)

  wheel <- endsWith(package, ".whl")
  if (wheel && startsWith(tolower(basename(package)), "tensorflow_cuda13-")) {
    if (any(projects %in% c("tensorflow", "tensorflow-cpu")))
      stop("Use a fresh environment to switch to tensorflow-cuda13.")
    return(package)
  }

  standard <- package
  if (cuda > 0L && !wheel) {
    if ("tensorflow-cpu" %in% projects)
      stop("Use a fresh environment to switch from tensorflow-cpu to a GPU wheel.")
    standard <- sub("^([^=<>!~]+)", "\\1[and-cuda]", package)
  }

  if (cuda == 13L && grepl("^tensorflow(==2\\.22\\.([0-9]+|\\*))?$", package) &&
      standalone) {
    other <- existing[projects != "tensorflow-cuda13"]
    if (all(other %in% c("numpy", "ipykernel", "tensorboard")))
      return(cuda13_wheels(standard))
  }

  if ("tensorflow-cuda13" %in% projects || all(cuda13_wheels() %in% existing))
    stop("Use a fresh environment to switch from tensorflow-cuda13 to tensorflow.")
  standard
}


# Mirror the virtualenv branch of reticulate's py_install_method_detect().
# A retained virtualenv wins over Conda. For a new environment, check the
# same starter as reticulate before it applies the requested Python version.
targets_virtualenv <- function(method, envname, conda, new_env, current) {
  if (is.null(envname) || method == "conda")
    return(FALSE)
  if (method == "virtualenv" || !is.null(current))
    return(TRUE)
  if (!new_env && reticulate::condaenv_exists(envname, conda))
    return(FALSE)

  python <- reticulate::virtualenv_starter()
  can_import <- function(module) {
    args <- c("-E", "-c", shQuote(paste("import", module)))
    system2(python, args, stdout = FALSE, stderr = FALSE) == 0L
  }
  !is.null(python) && (can_import("venv") || can_import("virtualenv"))
}


tensorflow_virtualenv <- function(envname) {
  if (is.null(envname) || !reticulate::virtualenv_exists(envname))
    return(NULL)
  python <- reticulate::virtualenv_python(envname)

  # As in reticulate, include the libraries of the venv and its starter.
  paths <- c(python, normalizePath(python, mustWork = FALSE))
  libs <- unique(file.path(dirname(dirname(paths)), "lib"))
  old <- Sys.getenv("LD_LIBRARY_PATH")
  if (nzchar(old))
    libs <- c(libs, old)
  env <- c("current", LD_LIBRARY_PATH = paste(libs, collapse = ":"))
  cmd <- "import sysconfig; print(sysconfig.get_path('platlib'))"
  site <- trimws(processx::run(python, c("-c", cmd), env = env)$stdout)

  # NVIDIA's CUDA 12 and 13 wheels can install libraries at the same paths,
  # even when another framework installed them before TensorFlow.
  pattern <- "^(tensorflow(_cuda13|_cpu)?|nvidia_.*_cu12)-[0-9].*\\.dist-info$"
  info <- list.files(site, pattern, ignore.case = TRUE)
  packages <- sub("-[0-9].*", "", info)
  list(bin = dirname(python), site = site, packages = chartr("_", "-", tolower(packages)))
}


configure_cuda_symlinks <- function(target) {
  if (is.null(target))
    return()
  tf <- file.path(target$site, "tensorflow")
  if (!dir.exists(tf))
    return()

  # NVIDIA's namespace packages may have no __file__. Link the wheel files
  # directly so TensorFlow can load its libraries and XLA can find ptxas.
  nvidia <- file.path(target$site, "nvidia")
  dirs <- list.dirs(nvidia, recursive = FALSE)
  libs <- list.files(file.path(dirs, "lib"), "\\.so(\\.|$)", full.names = TRUE)
  compiler <- if ("tensorflow-cuda13" %in% target$packages) "cu13" else "cuda_nvcc"
  from <- c(libs, file.path(nvidia, compiler, "bin", "ptxas"))
  to <- c(file.path(tf, basename(libs)), file.path(target$bin, "ptxas"))
  missing <- file.exists(from) & !file.exists(to) & !duplicated(to)
  if (any(missing))
    file.symlink(from[missing], to[missing])
}
