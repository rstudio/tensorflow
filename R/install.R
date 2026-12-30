#' Declare TensorFlow requirements or install TensorFlow
#'
#' @description
#'
#' `py_require_tensorflow()` declares the Python packages needed to use
#' TensorFlow with this package. Call it near the start of an R session, before
#' reticulate initializes Python:
#'
#' ```r
#' library(tensorflow)
#' py_require_tensorflow()
#' ```
#'
#' Beginning with reticulate version 1.41, reticulate can automatically resolve a
#' Python environment that satisfies all Python requirements declared with
#' `reticulate::py_require()`. Reticulate will take care of the details: it will
#' choose or create a suitable Python environment, install TensorFlow and its
#' Python dependencies, and make that environment available to this package. You
#' do not need to install Python packages or configure a Python environment
#' manually.
#'
#' In most circumstances, creating a persistent virtual environment by calling
#' `install_tensorflow()` is no longer necessary. If you select a Python
#' environment yourself, `py_require_tensorflow()` leaves its packages unchanged.
#'
#' The Python packages registered with `py_require()` by
#' `py_require_tensorflow()`:
#'
#' - On Linux, both functions detect NVIDIA GPUs and select a CUDA wheel
#' as described below. For CPU use, `py_require_tensorflow()` requests
#' `"tensorflow-cpu"` on x86-64 and `"tensorflow"` on ARM64.
#'
#' - On macOS: `"tensorflow"` is declared. The default package is not capable
#' of using the GPU. To enable TensorFlow usage of the GPU, call
#' `reticulate::py_require("tensorflow-metal")` before reticulate has
#' initialized Python. Note that not all features of TensorFlow work correctly
#' if `tensorflow-metal` is installed. There are known issues with random number
#' generators like `tf$random$stateless_uniform()`, likely others as well.
#'
#' - On Windows: `"tensorflow"` is declared. TensorFlow 2.10 was the last
#' release with GPU support on native Windows. To use a GPU with newer versions,
#' use TensorFlow via WSL.
#'
#' `py_require_tensorflow()` also requests `"tensorboard"` for [`tensorboard()`]
#' and `"numpy<2.6"` because TensorFlow versions 2.20 through 2.22.1 fail to
#' import with NumPy 2.6. Calling `reticulate::py_require("tensorflow")`
#' directly skips these requirements.
#'
#' `install_tensorflow()` remains available for users who want to explicitly
#' create a persistent virtual environment. By default, it installs TensorFlow
#' `r default_version` and TensorBoard. It applies the same NumPy limit to the
#' affected releases. To include additional optional dependencies, use
#' [`keras3::install_keras()`].
#'
#' @section NVIDIA GPUs on Linux:
#'   For standalone TensorFlow 2.22 installations on Linux x86-64 with
#'   Python 3.11 through 3.14, both functions select `tensorflow-cuda13[and-cuda]`
#'   when `nvidia-smi` reports driver version 580 or later and compute
#'   capability 7.5 or higher for every GPU. Other GPU installations use
#'   `tensorflow[and-cuda]` (CUDA 12), including on Python 3.10.
#'
#'   Both wheels provide the same Python module. Declare other requirements
#'   before calling `py_require_tensorflow()`. Adding packages that depend on
#'   `tensorflow` later can install both wheels. If you specify your own
#'   conditions, ensure only one wheel matches. Use a fresh environment to
#'   switch wheels.
#'
#'   By default, `py_require_tensorflow()` respects the TensorFlow distribution
#'   already declared with reticulate or installed in a selected virtualenv.
#'   For managed CUDA 13 installs, call `py_require_tensorflow()` explicitly
#'   with reticulate 1.44 or newer. Older versions, automatic registration
#'   via `PY_REQUIRE_TENSORFLOW=yes`, uv constraints, overrides and snapshot
#'   dates keep the standard wheel.
#'
#'   `install_tensorflow()` selects CUDA 13 only for virtualenvs, including
#'   those detected by `method = "auto"`. Conda and environments with
#'   NVIDIA CUDA 12 wheels keep CUDA 12. Version ranges, `extra_packages`,
#'   pip requirements, constraints, upload cutoffs and arguments passed
#'   through `...` also keep the standard wheel.
#'
#'   Both functions keep the standard wheel if the installer detects a
#'   configuration file (`uv.toml` or `pip.conf`), regardless of its contents.
#'
#' @section Custom Installation: `install_tensorflow()` or
#'   `keras3::install_keras()` isn't required to use tensorflow with the
#'   package. If you manually configure a python environment with the required
#'   dependencies, you can tell R to use it by pointing reticulate at it,
#'   commonly by setting an environment variable:
#'
#'   ``` R
#'   Sys.setenv("RETICULATE_PYTHON" = "~/path/to/python-env/bin/python")
#'   ```
#'
#' @section Apple Silicon: Beginning with Tensorflow version 2.13, the default
#'   tensorflow package now works on Apple Silicon. See
#'   \url{https://developer.apple.com/metal/tensorflow-plugin/} for instructions
#'   on how to install older versions of Tensorflow on macOS. Please note that
#'   not all operations are supported on Arm Mac GPUs. You can work around the
#'   missing operations by pinning operations to CPU. For example:
#'
#'   ```` R
#'   x <- array(runif(64*64), c(1, 64, 64))
#'   keras3::layer_random_rotation(x, .5)  # Error:
#'   # No registered 'RngReadAndSkip' OpKernel for 'GPU' devices
#'   # Pin the operation to the CPU to avoid the error
#'   with(tf$device("CPU"), keras3::layer_random_rotation(x, .5) ) # No Error
#'   ````
#'
#' @section Additional Packages:
#'
#'   If you wish to add additional PyPI packages to your Keras / TensorFlow
#'   environment you can either specify the packages in the `extra_packages`
#'   argument of `install_tensorflow()` or `install_keras()`, or alternatively
#'   install them into an existing environment using the
#'   [reticulate::py_install()] function. Note that `install_keras()` includes a
#'   set of additional python packages by default, see `?keras3::install_keras`
#'   for details.
#'
#' @md
#'
#' @inheritParams reticulate::py_install
#'
#' @param version TensorFlow version to install. Valid values include:
#'
#'   + `"default"` installs the latest patch release of TensorFlow `r default_version`.
#'
#'   + `"release"` installs the latest release version of tensorflow (which may
#'   be incompatible with the current version of the R package)
#'
#'   + A version specification like `"2.4"` or `"2.4.0"`. Note that if the patch
#'   version is not supplied, the latest patch release is installed (e.g.,
#'   `"2.4"` today installs version "2.4.2")
#'
#'   + For a range such as `">=2.20,<2.22"`, pip selects the release. Ranges
#'   limited to TensorFlow 2.17 or earlier retain the NumPy 1 requirement.
#'   Automatic Python selection uses the range bounds. Set `python_version`
#'   if you exclude individual releases or need a specific Python.
#'
#'   + `nightly` for the latest available nightly build.
#'
#'   + To any specification, you can append "-cpu" to install the cpu version
#'   only of the package (e.g., `"2.4-cpu"`)
#'
#'   + The full URL or path to a installer binary or python *.whl file.
#'
#' @param envname The name or path of the Python environment to install into.
#'   Defaults to `"r-tensorflow"`. With `NULL`, [reticulate::py_install()]
#'   uses the active virtualenv or conda environment when available. If a
#'   reticulate-managed environment is already initialized, specify a persistent
#'   environment by name or use `py_require_tensorflow()`.
#'
#' @param extra_packages Additional Python packages to install along with
#'   TensorFlow.
#'
#' @param restart_session Restart R session after installing (note this will
#'   only occur within RStudio).
#'
#' @param python_version Select the Python used to create the virtualenv.
#'   For TensorFlow 2.22, reticulate selects Python 3.10 through 3.14 by default.
#'   Supply a version such as `"3.13"`, a constraint such as `">=3.10,<3.15"`,
#'   or a path to a Python executable such as `"/path/to/bin/python3"`.
#'   The supplied value is passed to `reticulate::virtualenv_starter()`.
#'   The Python version must be compatible with the requested TensorFlow version.
#'   See the TensorFlow system requirements at
#'   <https://www.tensorflow.org/install/pip#system-requirements>
#'
#' @param conda_python_version Passed to conda (only applicable if `method =
#'   "conda"`)
#'
#' @param cuda Whether to install the required CUDA libraries through pip.
#'   By default, `install_tensorflow()` installs them on Linux when it detects
#'   an NVIDIA GPU and the requested TensorFlow version is 2.14 or later.
#'
#' @param metal Whether to install `tensorflow-metal` pip package on Arm Macs.
#'   This enables tensorflow to use the GPU. Pass a string to install a specific
#'   version like `"tensorflow-metal==0.7.*`.
#'
#' @param pip_ignore_installed Whether pip should ignore installed python
#'   packages and reinstall all already installed python packages.
#'
#' @param new_env If `TRUE`, any existing Python virtual environment and/or
#'   conda environment specified by `envname` is deleted first. This requires
#'   a name or path in `envname` and cannot be used with `envname = NULL`.
#'
#' @param use_gpu On Linux, set to `TRUE` to request a CUDA wheel
#'   or `FALSE` for CPU only. The default (`NA`) detects whether a GPU is
#'   available. This argument has no effect on macOS or Windows.
#'
#' @param ... other arguments passed to [`reticulate::conda_install()`] or
#'   [`reticulate::virtualenv_install()`], depending on the `method` used.
#'
#' @seealso
#' -  [`keras3::install_keras()`]
#' -  <https://tensorflow.rstudio.com/reference/tensorflow/install_tensorflow>
#'
#' @export
install_tensorflow <-
function(method = c("auto", "virtualenv", "conda"),
         conda = "auto",
         version = "default",
         envname = "r-tensorflow",
         extra_packages = NULL,
         restart_session = TRUE,
         conda_python_version = NULL,
         ...,
         cuda = NULL,
         # tensorflow-metal broken w/ TF v2.16 and default keras:
         # https://github.com/tensorflow/tensorflow/issues/63854#issuecomment-2011725507
         metal = FALSE, #is_mac_arm64(),
         pip_ignore_installed = FALSE,
         new_env = identical(envname, "r-tensorflow"),
         python_version = NULL) {

  method <- match.arg(method)
  if (is.null(envname) && new_env)
    stop("Specify an environment name or path in 'envname' when 'new_env = TRUE'.")

  # verify 64-bit
  if (.Machine$sizeof.pointer != 8) {
    stop("Unable to install TensorFlow on this platform.",
         "Binary installation is only available for 64-bit platforms.")
  }

  # some special handling for windows
  if (is_windows()) {

    # avoid DLL in use errors
    if (py_available()) {
      stop("You should call install_tensorflow()/install_keras() only in a fresh ",
           "R session that has not yet initialized Keras and TensorFlow (this is ",
           "to avoid DLL in use errors during installation)")
    }

    if(grepl("gpu", as.character(version), ignore.case = TRUE))
      warning("Caution: TensorFlow 2.10 was the last TensorFlow release that supported GPU on native-Windows. Starting with TensorFlow 2.11, you will need to install TensorFlow in WSL2, or install a CPU-only version of TensorFlow.",
              if(identical(.Platform$GUI, "RStudio")) " For a guide on how to use RStudio with WSL2, see https://support.posit.co/hc/en-us/articles/360049776974-Using-RStudio-Server-in-Windows-WSL2")

  }

  # py_install() would forward only packages to py_require(), dropping
  # pip options and potentially the TensorFlow requirement itself.
  config <- if (is.null(envname) && reticulate::py_available()) reticulate::py_config()
  if (isTRUE(config$ephemeral))
    stop("Use py_require_tensorflow() for a managed environment or specify a persistent envname.")

  tf_package_spec <- parse_tensorflow_version(version)
  deps <- tensorflow_dependencies(tf_package_spec)

  if (is.null(cuda)) {
    supported <- !endsWith(tf_package_spec, ".whl") &&
      (tf_package_spec == "tensorflow" || isTRUE(extract_numeric_version(tf_package_spec) >= "2.14"))
    cuda <- if (supported) NA else FALSE
  }
  if (startsWith(tf_package_spec, "tensorflow-cpu"))
    cuda <- FALSE
  cuda <- detect_cuda(cuda)

  # Match py_install(envname = NULL) before inspecting the target. Leave
  # an active Conda environment to reticulate, including its choice of conda.
  if (is_linux() && is.null(envname)) {
    config <- config %||% tryCatch(reticulate::py_discover_config(), error = function(e) NULL)
    if (length(config$prefix) && !isTRUE(config$ephemeral) &&
        reticulate::virtualenv_exists(config$prefix)) {
      envname <- config$prefix
      method <- "virtualenv"
    } else if (method != "conda" && !isTRUE(as.logical(config$conda))) {
      envname <- Sys.getenv("RETICULATE_PYTHON_ENV", unset = "r-reticulate")
    }
  }
  current <- if (is_linux() && method != "conda" && !new_env)
    tensorflow_virtualenv(envname)

  # Conda activation or custom pip arguments can add other requirements.
  wheels <- tensorflow_wheels(
    tf_package_spec, cuda, existing = c(extra_packages, current$packages),
    standalone = !length(extra_packages) && ...length() == 0L &&
      !has_custom_requirements("pip", current) &&
      targets_virtualenv(method, envname, conda, new_env, current)
  )
  packages <- unique(c(wheels, deps$packages, as.character(extra_packages)))

  if (isTRUE(metal)) repeat {
    tf_ver <- extract_numeric_version(tf_package_spec)
    if(is.na(tf_ver))
      break

    if(tf_ver >= "2.14")
      metal <- "tensorflow-metal>1.0.1"
    else if (tf_ver >= "2.13")
      metal <- "tensorflow-metal>=1.0.1"
    else if (tf_ver >= "2.12")
      metal <- "tensorflow-metal==0.8.*"
    else
      # https://pypi.org/project/tensorflow-metal/
      metal <- "tensorflow-metal"

    break
  }

  python_version <- python_version %||% conda_python_version
  if (method %in% c("auto", "virtualenv") && is.null(python_version)) {
    python_version <- deps$python_version
    if (is.null(python_version)) {
      # Keep the existing preference for older releases and custom builds.
      available <- reticulate::virtualenv_starter(">=3.9,<3.13", all = TRUE)
      versions <- available$version[, 1:2]
      if (any(versions >= "3.10"))
        versions <- versions[versions >= "3.10"]
      if (length(versions))
        python_version <- min(versions)
    }
  }

  if (isTRUE(new_env)) {

    if (method %in% c("auto", "virtualenv") &&
        reticulate::virtualenv_exists(envname))
      reticulate::virtualenv_remove(envname = envname, confirm = FALSE)

    if (method %in% c("auto", "conda")) {
      if (!is.null(tryCatch(conda_python(envname, conda = conda),
                            error = function(e) NULL)))
        reticulate::conda_remove(envname, conda = conda)
    }

  }

  py_install_args <- list(
    packages       = packages,
    envname        = envname,
    method         = method,
    conda          = conda,
    python_version = python_version,
    pip            = TRUE,
    pip_ignore_installed = pip_ignore_installed,
    ...
  )

  # now ignored, superseded by `cuda`
  py_install_args$configure_cudnn <- NULL

  # Older reticulate versions strip quotes from package names. Preserve
  # the Python markers by passing each requirement as a quoted pip argument.
  if (length(wheels) == 2L) {
    py_install_args$method <- "virtualenv"
    py_install_args$packages <- deps$packages
    py_install_args$pip_options <- shQuote(wheels)
  }
  do.call(reticulate::py_install, py_install_args)

  if(is_string(metal)) {
    py_install_args$packages <- metal
    if (length(wheels) == 2L)
      py_install_args$pip_options <- NULL
    tryCatch(do.call(reticulate::py_install, py_install_args),
             error = function(e) {
               message(e)
               message("No suitable version of the 'tensorflow-metal' found. You can ",
                       "use TensorFlow with CPU only, or install a previous release ",
                       "of tensorflow that has GPU support on ARM macs with ",
                       "`tensorflow::install_tensorflow(version = '2.13')`")
             })
  }

  if (cuda > 0L && is_linux() && method != "conda")
    configure_cuda_symlinks(tensorflow_virtualenv(envname))

  cat("\nInstallation complete.\n\n")

  if (restart_session &&
      requireNamespace("rstudioapi", quietly = TRUE) &&
      rstudioapi::hasFun("restartSession"))
    rstudioapi::restartSession()

  invisible(NULL)
}


register_tensorflow_requirements <- function(use_gpu = NA, standalone) {
  packages <- if (is_linux())
    linux_tensorflow_requirements(use_gpu, standalone)
  else
    "tensorflow"
  deps <- tensorflow_dependencies("tensorflow")
  # Leave managed Python selection to reticulate.
  reticulate::py_require(c(packages, deps$packages))
}


linux_tensorflow_requirements <- function(use_gpu, standalone) {
  manifest <- reticulate::py_require()
  projects <- requirement_names(manifest$packages)
  paired <- all(cuda13_wheels() %in% manifest$packages)
  # py_require() is additive. A plain request cannot remove a CUDA extra.
  if (isFALSE(use_gpu)) {
    standard <- manifest$packages[projects == "tensorflow"]
    if (paired || "tensorflow-cuda13" %in% projects ||
        any(grepl("\\[[^]]*\\band[-._]+cuda\\b", standard, ignore.case = TRUE)))
      stop("CUDA dependencies have already been requested. For CPU only, start ",
           "a fresh R session with PY_REQUIRE_TENSORFLOW unset.")
  }
  if (paired)
    return(NULL)

  # Reticulate checks declared packages even in a user-selected virtualenv.
  # Keep the user's choice. Only look for an installed wheel on an explicit
  # call, never during namespace loading.
  distributions <- c("tensorflow", "tensorflow-cpu", "tensorflow-cuda13")
  declared <- intersect(distributions, projects)
  current <- if (standalone && !length(declared) && !reticulate::py_available())
    tensorflow_virtualenv(reticulate::py_discover_config()$prefix)
  installed <- intersect(distributions, current$packages)
  chosen <- c(declared, installed)
  # A declared wheel already has a requirement. Only add an installed one.
  if (is.na(use_gpu) && "tensorflow-cpu" %in% chosen)
    return(installed)

  cuda <- detect_cuda(use_gpu)
  if (cuda > 0L && "tensorflow-cuda13" %in% chosen)
    return("tensorflow-cuda13[and-cuda]")
  if (is.na(use_gpu) && cuda == 0L && length(chosen))
    return(installed)

  package <- "tensorflow"
  if (cuda == 0L && Sys.info()[["machine"]] == "x86_64" && !"tensorflow" %in% chosen)
    package <- "tensorflow-cpu"

  # Earlier reticulate releases use uv run, which can also read project
  # configuration. uv tool run only uses system and user configuration.
  tensorflow_wheels(
    package, cuda, existing = c(manifest$packages, current$packages),
    standalone = standalone && as.package_version(getNamespaceVersion("reticulate")) >= "1.44" &&
      is.null(manifest$exclude_newer) && !has_custom_requirements("uv")
  )
}


tensorflow_dependencies <- function(tf_package) {
  deps <- list(packages = character(), python_version = NULL)
  if (startsWith(tf_package, "tf-nightly") || endsWith(tf_package, ".whl"))
    return(deps)

  # Use the range bounds for compatibility. Leave resolution to pip.
  terms <- strsplit(tf_package, ",", fixed = TRUE)[[1L]]
  versions <- extract_numeric_version(terms)

  # ==2.* and ~=2.14 allow later minors, up to the next major release.
  major_only <- (grepl("==", terms) & is.na(versions[, 2L])) |
    (grepl("~=", terms) & is.na(versions[, 3L]))
  before <- function(release)
    any((major_only & versions[, 1L] < numeric_version(release)[, 1L]) |
        (!major_only & grepl("<=|==|~=", terms) & versions < release) |
        (grepl("<[^=]", terms) & versions <= release))
  after <- function(release)
    any((grepl("==|>=|~=", terms) & versions > release) |
        (grepl(">[^=]", terms) & versions >= release))

  if (before("2.18"))
    deps$packages <- "numpy<2"
  if (before("2.20"))
    return(deps)

  # TensorFlow 2.21 dropped TensorBoard and Python 3.9. 2.22 added Python 3.14.
  if (!before("2.21"))
    deps$packages <- "tensorboard"
  minimum <- if (all(is.na(versions)) || after("2.20.0")) ">=3.10" else ">=3.9"
  maximum <- if (before("2.22")) "<3.14" else "<3.15"
  deps$python_version <- paste(minimum, maximum, sep = ",")

  # NumPy 2.6 made np.issubdtype a built-in that tf_export can't annotate.
  # Remove the unpinned restriction once a release includes
  # https://github.com/tensorflow/tensorflow/pull/131183
  if (!after("2.22.1"))
    deps$packages <- c(deps$packages, "numpy<2.6")

  deps
}

default_version <- numeric_version("2.22")

parse_tensorflow_version <- function(version) {
  # returns unquoted string directly passable to pip, e.g 'tensorflow==2.5.*'

  if(is.null(version) || is.na(version) || version %in% c("", "release"))
    return("tensorflow")

  version <- as.character(version) # if numeric_version()

  if(version == "release-cpu")
    return("tensorflow-cpu")

  # full path to whl.
  if (grepl("^.*\\.whl$", version))
    return(normalizePath(version))

  if (grepl("nightly", version)) {
    if(!startsWith(version, "tf-"))
      version <- paste0("tf-", version)
    return(version)
  }

  version <- gsub("[[:space:]]+", "", version)
  package <- "tensorflow"
  if(grepl(".*(cpu|gpu)$", version)) {
    # append {-cpu,-gpu} suffix to package
    package <- sprintf("%s-%s", package, sub(".*-(cpu|gpu)$", "\\1", version))

    # strip -?{cpu,gpu} suffix from version
    version <- sub("(.*?)-?([cg]pu)$", "\\1", version)
  }

  if(version %in% c("default", ""))
    version <- default_version

  # Expand bare versions and equality pins only. Inequalities don't accept .*.
  if (grepl("^(==)?[0-9]+(\\.[0-9]+)?$", version))
    version <- paste0(version, ".*")

  if (!grepl("[><=]", version))
    version <- sprintf("==%s", version)

  paste0(package, version)
}


extract_numeric_version <- function(x, strict = FALSE) {
  x <- as.character(x)
  x <- gsub("-", ".", x, fixed = TRUE)
  x <- gsub("[^0-9.]", "", x, perl = TRUE)
  x <- gsub("\\.+", ".", x)
  x <- sub("^\\.+", "", x)
  x <- sub("\\.+$", "", x)
  numeric_version(x, strict = strict)
}
