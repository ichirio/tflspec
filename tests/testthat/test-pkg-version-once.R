# An installed package's version is not read from its files at every call
# (a study's files each asked for tflspec's: 700 reads of one description)

test_that(".pkg_version() gives packageVersion()'s value, a loaded package's from its namespace", {
  expect_identical(.pkg_version("tflspec"), utils::packageVersion("tflspec"))
  n <- 0L
  local_mocked_bindings(packageVersion = function(...) { n <<- n + 1L; package_version("0.0.1") },
                        .package = "utils")
  for (i in 1:20) .pkg_version("tflspec")
  expect_identical(n, 0L)
})

test_that(".pkg_version() reads the version of a package not loaded once", {
  skip_if(isNamespaceLoaded("splines"))
  n <- 0L
  local_mocked_bindings(packageVersion = function(...) { n <<- n + 1L; package_version("9.9.9") },
                        .package = "utils")
  rm(list = ls(.pkg_versions), envir = .pkg_versions)
  withr::defer(rm(list = ls(.pkg_versions), envir = .pkg_versions))
  for (i in 1:20) v <- .pkg_version("splines")
  expect_identical(n, 1L)
  expect_identical(as.character(v), "9.9.9")
})

test_that(".pkg_version() of a package that is not installed is packageVersion()'s error", {
  expect_error(.pkg_version("nopackagehere"), "nopackagehere")
})

test_that("a file with no packages: stamp does not ask for the version", {
  n <- 0L
  local_mocked_bindings(.pkg_version = function(...) { n <<- n + 1L; package_version("1.0.0") })
  expect_identical(.yaml_newer_note("spec_version: 3\nstudy: A\n"), "")
  expect_identical(n, 0L)
  note <- .yaml_newer_note("packages:\n  tflspec: 99.0.0\n")
  expect_match(note, "written with tflspec 99.0.0")
  expect_identical(n, 1L)
})
