# Moved out of tests/testthat/test-spec-ai-tools.R (attic).

test_that("a style's widths are the fallback: a template's own widths go over them", {
  pc <- function(from, tpl = NULL) {
    o <- list(content = list(tfl_item("plan_columns",
      list(widths = list(row_label = 40, .values = 18)), from = from)))
    if (!is.null(tpl)) attr(o, "template") <- tpl
    o
  }
  auto <- list(name = "stf_t02_demog", args = list())
  expect_identical(tflspec:::.tpl_get("stf_t02_demog", "test")$params$widths$default, "auto")
  # (a template that says its widths, "auto": the style's do not count)
  expect_false(tflspec:::.ai_has_widths(pc("defaults", auto)))
  expect_false(tflspec:::.ai_has_widths(pc("style:small_table", auto)))
  # (no template, one with no widths param (pk_conc), or widths NULL: the
  # style's are the report's)
  expect_true(tflspec:::.ai_has_widths(pc("defaults", list(name = "pk_conc", args = list()))))
  expect_true(tflspec:::.ai_has_widths(pc("defaults")))
  expect_true(tflspec:::.ai_has_widths(pc("defaults", list(name = "stf_t02_demog", args = list(widths = NULL)))))
  # (the template's or the report's own item always counts)
  expect_true(tflspec:::.ai_has_widths(pc("template:stf_t02_demog", auto)))
  expect_true(tflspec:::.ai_has_widths(pc("own", auto)))
})

test_that("widths auto replaces the style's fixed widths in place, its other arguments kept", {
  o <- list(kind = "table", codelists = list(), content = list(
    tfl_item("table_plan", list(cols = "TRT01A")),
    tfl_item("plan_columns", list(decimal = ".values", widths = list(row_label = 40, .values = 18)),
             from = "defaults"),
    tfl_item("plan_paginate_rows", list(n = 20))))
  attr(o, "template") <- list(name = "stf_t02_demog", args = list(by = "TRT01A", total = FALSE))
  ard <- data.frame(group1 = "TRT01A", group1_level = I(list("A", "B")), stringsAsFactors = FALSE)
  out <- tflspec:::.tpl_auto_widths(o, ard)
  fns <- vapply(out, `[[`, "", "fn")
  expect_identical(sum(fns == "plan_columns"), 1L)
  pc <- out[[which(fns == "plan_columns")]]
  expect_equal(pc$args$widths, c(35, 65 / 2, 65 / 2))
  expect_identical(pc$args$decimal, ".values")
  expect_identical(pc$from, "template:stf_t02_demog")
  # (no template's say: the style's widths stay)
  attr(o, "template")$args$widths <- NULL
  attr(o, "template")$args <- c(attr(o, "template")$args, list(widths = NULL))
  expect_identical(tflspec:::.tpl_auto_widths(o, ard), o$content)
})
