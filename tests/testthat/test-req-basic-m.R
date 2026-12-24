# Basic normal-path tests of chapter 1 and 2 requirements (functional spec,
# tfl_dev spec/tflspec/01-template-spec.md, 02-parts-spec.md), named by their
# IDs.  One check of each requirement only; the edges and errors come after
# the spec settles.  Fictional data only.

rbm_def <- function(name) tflspec:::.tpl_def(paste0("tflspec_v1/", name))

rbm_fns <- function(name) vapply(rbm_def(name)$content, tflspec:::.tpl_card_fn, "")

test_that("SR0270 SR0269 SR0280 SR0027 SR0026 SR0290 SR0354 the shipped series folder: series.yml, a file a template, the styles in templates/, the parts files, R/", {
  d <- system.file("series", "tflspec_v1", package = "tflspec")
  expect_true(file.exists(file.path(d, "series.yml")))
  expect_true(dir.exists(file.path(d, "R")))
  parts <- c("options.yml", "ard_methods.yml", "ard_statistics.yml", "code_templates.yml", "setup_code.yml")
  expect_true(all(file.exists(file.path(d, parts))))
  tp <- list.files(file.path(d, "templates"), "[.]yml$")
  expect_true(all(c("page_standard.yml", "page_small.yml", "style_table.yml", "style_figure.yml") %in% tp))
  # each file defines the template of its own name
  for (f in tp) {
    y <- tflspec:::.series_read_yaml(file.path(d, "templates", f))
    expect_identical(y$name, sub("[.]yml$", "", f), info = f)
  }
  # the series' name is `name:`, not its package's
  s <- tfl_series_read("tflspec_v1")
  expect_identical(s$name, "tflspec_v1")
  expect_identical(s$package, "tflspecv1")
})

test_that("SR0267 the series are searched only in the places of 1-2-1-1: no option, no other folder", {
  withr::local_options(tflspec.series_dir = NULL, tflspec.series_packages = NULL)
  dirs <- tflspec:::.series_search_dirs(NULL)
  dirs <- dirs[nzchar(dirs)]
  expect_identical(normalizePath(dirs, winslash = "/"),
                   normalizePath(system.file("series", package = "tflspec"), winslash = "/"))
})

test_that("SR1254 SR1255 derive: wrap breaks a text at a width; pick takes each name's text from a map, else the other map, else the name", {
  e <- tflspec:::.tr_derive(list(
    w = list(wrap = "{t}", width = 10),
    p = list(pick = "{nm}", from = "{m}", `else` = "{o}")),
    list(t = "Time since randomization", nm = c("a", "b", "c"), m = list(a = "A text"), o = list(b = "B text")),
    c("t", "nm", "m", "o"), "t/x")
  expect_true(grepl("\n", e$w, fixed = TRUE))
  expect_identical(e$p, c("A text", "B text", "c"))
})

test_that("SR0039 a report that uses the empty template writes its four steps itself", {
  withr::local_options(tflspec.series_dir = normalizePath(test_path("fixtures", "series"), winslash = "/"))
  o <- tfl_template_resolve(list(
    id = "T-1", kind = "table", label = "A table",
    template = list(name = "tflspec_chain/empty"),
    data = list(list(id = "adsl_sub", from = "adsl")),
    analysis = list(list(id = "CAT", method = "categorical", data = "adsl_sub", variables = list("SEX"))),
    content = list(list(plan_empty = list(text = "Nothing.")))))
  expect_identical(vapply(o$content, function(i) i$fn, ""), "plan_empty")
  expect_identical(vapply(o$ard$analyses, function(a) a$id, ""), "CAT")
})

test_that("SR0149 a listing's content has one plan_listing", {
  expect_identical(sum(rbm_fns("l_records") == "plan_listing"), 1L)
})

test_that("SR0153 a figure's content ends with rtfplot", {
  for (n in c("f_box", "f_trend")) {
    f <- rbm_fns(n)
    expect_identical(f[length(f)], "rtfplot", info = n)
  }
})

test_that("SR0362 the look of the output is the style's rtf_style", {
  p <- tflspec:::.tpl_def("tflspec_v1/page_standard")
  expect_true("rtf_style" %in% names(p$page))
})

test_that("SR0391 the KM confidence interval is log-log, from the ARD method's default", {
  expect_identical(tflspec:::.km_conf_type_default(), "log-log")
})

test_that("SR0580 a function ggplot2 renamed takes its new name's arguments (coord_trans -> coord_transform)", {
  skip_if_not_installed("ggplot2", "4.0.0")
  expect_identical(tflspec:::.schema_gg_takes("coord_trans"), tflspec:::.schema_gg_takes("coord_transform"))
  expect_true(length(tflspec:::.schema_gg_takes("coord_trans")) > 0L)
})
