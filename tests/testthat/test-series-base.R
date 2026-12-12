# The series base (PS-12, canon 12-04): tfl_series_base() writes tflspec_v1
# as a new series in an R package's source form, and the series is read
# from it (inst/series.yml, R/ one up).  Fictional names only.

base_dir <- function(name = "acme_v1", env = parent.frame(), ...) {
  root <- withr::local_tempdir(.local_envir = env)
  d <- file.path(root, name)
  tfl_series_base(d, name, ...)
  d
}

test_that("tfl_series_base() writes the package form with every template and function", {
  d <- base_dir()
  from <- system.file("series", "tflspec_v1", package = "tflspec")
  expect_true(all(file.exists(file.path(d, c("DESCRIPTION", "NAMESPACE", "LICENSE", "README.md",
                                             "inst/series.yml")))))
  expect_setequal(list.files(file.path(d, "inst", "templates")),
                  list.files(file.path(from, "templates"), pattern = "[.]yml$"))
  expect_setequal(list.files(file.path(d, "R")), list.files(file.path(from, "R")))
  expect_false(file.exists(file.path(d, "series.yml")))
  desc <- read.dcf(file.path(d, "DESCRIPTION"))
  expect_identical(unname(desc[1L, "Package"]), "tflspec.ext.acme.v1")
  ns <- readLines(file.path(d, "NAMESPACE"))
  expect_true("export(sample_km_plot)" %in% ns)
})

test_that("the written series reads as a series, its values tflspec_v1's", {
  d <- base_dir(label = "Acme \"house\" templates")
  s <- tfl_series_read("acme_v1", dir = dirname(d))
  v1 <- tfl_series_read("tflspec_v1", dir = system.file("series", package = "tflspec"))
  expect_identical(s$name, "acme_v1")
  expect_identical(s$package, "tflspec.ext.acme.v1")
  expect_identical(s$label, "Acme \"house\" templates")
  expect_identical(s$released, format(Sys.Date()))
  expect_identical(s$values, v1$values)
  expect_identical(s$descriptions, v1$descriptions)
  expect_identical(sort(sub("^[^:]+::", "", names(s$functions))),
                   sort(sub("^[^:]+::", "", names(v1$functions))))
  expect_true(all(startsWith(names(s$functions), "tflspec.ext.acme.v1::")))
  expect_identical(normalizePath(s$r_dir), normalizePath(file.path(d, "R")))
  expect_identical(tfl_series_dir("acme_v1", dir = dirname(d)),
                   normalizePath(file.path(d, "inst"), winslash = "/"))
  l <- tfl_series_list(dir = dirname(d))
  expect_identical(l$path[l$name == "acme_v1"], normalizePath(file.path(d, "inst"), winslash = "/"))
})

test_that("the package name is the caller's when given", {
  d <- base_dir("acme_v2", package = "acmetpl")
  expect_identical(tfl_series_read("acme_v2", dir = dirname(d))$package, "acmetpl")
  expect_identical(unname(read.dcf(file.path(d, "DESCRIPTION"))[1L, "Package"]), "acmetpl")
})

test_that("tfl_series_base() stops on a bad name, package or folder", {
  root <- withr::local_tempdir()
  expect_error(tfl_series_base(file.path(root, "x"), "Acme"), "not a series name")
  expect_error(tfl_series_base(file.path(root, "x"), "tflspec_v1"), "name of its own")
  expect_error(tfl_series_base(file.path(root, "x"), "acme_v1", package = "acme_tpl"),
               "package is an R package's name")
  writeLines("x", file.path(root, "f"))
  expect_error(tfl_series_base(root, "acme_v1"), "is not empty")
  expect_error(tfl_series_base(file.path(root, "f"), "acme_v1"), "is not empty|is a file")
})
