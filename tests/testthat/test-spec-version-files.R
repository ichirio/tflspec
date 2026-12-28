# SR0011 (9-2-1): a template definition, options.yml and data.yml take `spec_version`; the series' files carry it
# as their first line; a missing one stays allowed (the file is read as of the current form)

test_that("every file of the series says its spec_version first", {
  skip_on_cran()
  dir <- system.file("series/tflspec_v1", package = "tflspec")
  skip_if(!nzchar(dir))
  f <- c(list.files(dir, "[.]yml$", full.names = TRUE), list.files(file.path(dir, "templates"), "[.]yml$", full.names = TRUE))
  expect_gt(length(f), 30L)
  first <- vapply(f, function(p) readLines(p, n = 1L, encoding = "UTF-8", warn = FALSE), "")
  expect_identical(unname(first[first != "spec_version: 3"]), character())
})

test_that("a template definition's spec_version: none, 3 are read; below 3, above this tflspec's and not a number stop", {
  def <- function(...) list(...)
  ok <- function(y) .tpl_def_check(y, "t_x", "t_x.yml")
  expect_no_error(ok(def(name = "t_x", label = "X")))
  expect_no_error(ok(def(spec_version = 3L, name = "t_x", label = "X")))
  e <- tryCatch(ok(def(spec_version = 2L, name = "t_x", label = "X")), error = function(e) conditionMessage(e))
  expect_match(e, "spec_version", fixed = TRUE)
  expect_match(e, "write `spec_version: 3`", fixed = TRUE)
  e <- tryCatch(ok(def(spec_version = 4L, name = "t_x", label = "X")), error = function(e) conditionMessage(e))
  expect_match(e, "Update tflspec", fixed = TRUE)
  e <- tryCatch(ok(def(spec_version = "three", name = "t_x", label = "X")), error = function(e) conditionMessage(e))
  expect_match(e, "spec_version", fixed = TRUE)
})

test_that("options.yml and data.yml take spec_version the same way", {
  expect_identical(nrow(.options_yml_key_problems(list(tokens = list(COMPANY = "A")))), 0L)
  expect_identical(nrow(.options_yml_key_problems(list(spec_version = 3L, tokens = list(COMPANY = "A")))), 0L)
  p <- .options_yml_key_problems(list(spec_version = 4L))
  expect_identical(nrow(p), 1L)
  expect_match(p$text, "Update tflspec", fixed = TRUE)
  expect_identical(nrow(.data_yml_key_problems(list(datasets = list()))), 0L)
  expect_identical(nrow(.data_yml_key_problems(list(spec_version = 3L, datasets = list()))), 0L)
  p <- .data_yml_key_problems(list(spec_version = 2L))
  expect_identical(nrow(p), 1L)
  expect_match(p$text, "write `spec_version: 3`", fixed = TRUE)
})
