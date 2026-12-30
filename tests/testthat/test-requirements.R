test_that("py_require_tensorflow() requests compatible CPU packages", {
  requirements <- callr::r(function() {
    Sys.unsetenv("PY_REQUIRE_TENSORFLOW")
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
