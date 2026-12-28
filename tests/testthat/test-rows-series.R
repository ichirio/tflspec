# Rows of chapter 3 about the series and the table styles that no test
# named: one basic check each.  Fictional data only.

rs_tpl <- function(name, ...) {
  f <- withr::local_tempfile(fileext = ".yml", .local_envir = parent.frame())
  writeLines(c("id: T-1", "kind: table", "label: x", "template:", paste0("  name: tflspec_v1/", name), ...), f)
  tfl_template_resolve(.series_read_yaml(f), study = list(settings = list()))
}

rs_base <- c("  population: SAF", "  by: TRT01A", "  continuous: [AGE]")

rs_params <- function(name) {
  .series_read_yaml(file.path(tfl_series_dir("tflspec_v1"), "templates", paste0(name, ".yml")))$params
}

rs_card <- function(o, fn) Filter(function(it) identical(it$fn, fn), o$content)

test_that("SR0713 a table's look is six cards of style_table, each with its id", {
  o <- rs_tpl("t_summary", rs_base)
  ids <- c(plan_cells = "cells", plan_stub = "stub", plan_blanks = "blanks", plan_columns = "columns",
           plan_style = "style", plan_col_header = "header")
  for (fn in names(ids)) {
    hit <- rs_card(o, fn)
    expect_length(hit, 1L)
    expect_identical(hit[[1L]]$id, ids[[fn]], info = fn)
  }
})

test_that("SR0717 a layout's col_header makes the card id: header, in place of style_table's", {
  o0 <- rs_tpl("t_summary", rs_base)
  o <- rs_tpl("t_summary", rs_base, "  col_header:",
              "    - {line: 1, cols: row_label, text: Own}",
              "    - {line: 1, cols: .values, span: TRT01A, text: \"{col1}\"}",
              "    - {line: 2, cols: .values, span: each, text: \"{col}\"}")
  h <- rs_card(o, "plan_col_header")
  expect_length(h, 1L)
  expect_identical(h[[1L]]$id, "header")
  expect_true("Own" %in% unlist(h[[1L]]$args$header))
  expect_false("Own" %in% unlist(rs_card(o0, "plan_col_header")[[1L]]$args$header))
  # the other cards are the same
  expect_identical(vapply(o$content, function(it) it$fn, ""), vapply(o0$content, function(it) it$fn, ""))
})

test_that("SR0320 SR0321 the header's N and the percentages' denominator are two arguments, written out in the layouts", {
  for (t in c("t_summary", "t_hierarchy", "t_shift", "sample_dm_fn")) {
    p <- rs_params(t)
    expect_true(all(c("col_header_n_data", "denominator") %in% names(p)), info = t)
    expect_identical(p$col_header_n_data$default, "adsl_sub", info = t)
    expect_true("default" %in% names(p$denominator), info = t)
    expect_null(p$denominator$default, info = t)
  }
  for (t in c("t_event", "t_by_visit")) {
    p <- rs_params(t)
    expect_identical(p$col_header_n_data$default, "adsl_sub", info = t)
    expect_false("denominator" %in% names(p), info = t)
  }
})

test_that("SR0737 the percentages' denominator is the denominator's data row, else the header's N row", {
  den <- function(o) unique(unlist(lapply(o$ard$analyses, function(a) a$denominator)))
  expect_identical(den(rs_tpl("t_summary", c(rs_base, "  categorical: [SEX]"))), "adsl_sub")
  o <- rs_tpl("t_summary", c(rs_base, "  categorical: [SEX]", "  denominator: den_sub", "data:",
                             "  - {id: den_sub, from: ADSL, population: SAF}"))
  expect_identical(den(o), "den_sub")
})

test_that("SR0929 t_dm_baseline's by defaults to TRT01A and is not required", {
  p <- rs_params("t_dm_baseline")
  expect_identical(unlist(p$by$default), "TRT01A")
  expect_no_error(rs_tpl("t_dm_baseline", "  continuous: [AGE]"))
})

test_that("SR0725 style_figure holds the figure look's values: settings, colours, markers", {
  fs <- .series_read_yaml(file.path(tfl_series_dir("tflspec_v1"), "templates", "style_figure.yml"))$figure_style
  v <- stats::setNames(vapply(fs$settings, function(r) as.character(r$value %||% ""), ""),
                       vapply(fs$settings, function(r) paste0(r$type %||% "all", ":", r$key), ""))
  expect_identical(v[["all:base_size"]], "10")
  expect_identical(v[["all:axis_text_size"]], "8")
  expect_identical(v[["all:theme"]], "boxed")
  expect_identical(v[["all:line_width"]], "0.3")
  expect_identical(v[["all:width"]], "7.3")
  expect_identical(v[["all:height"]], "4.2")
  expect_identical(v[["all:dpi"]], "300")
  tr <- vapply(Filter(function(r) identical(r$palette, "treatment"), fs$colours), function(r) r$colour, "")
  expect_identical(tr, c("#0072B2", "#D55E00", "#009E73", "#CC79A7", "#E69F00", "#56B4E9"))
  expect_identical(fs$markers[[1L]]$marker, "Death")
  expect_identical(fs$markers[[1L]]$shape, "25")
})

test_that("SR0740 t_summary's default header is style_table's: Characteristic, the groups, (N=); col_header replaces all of it", {
  txt <- unlist(rs_card(rs_tpl("t_summary", rs_base), "plan_col_header")[[1L]]$args$header)
  expect_true("Characteristic" %in% txt)
  expect_true(any(grepl("(N={n})", txt, fixed = TRUE)))
  own <- rs_tpl("t_summary", rs_base, "  col_header:",
                "    - {line: 1, cols: row_label, text: Own}",
                "    - {line: 1, cols: .values, span: TRT01A, text: \"{col1}\"}",
                "    - {line: 2, cols: .values, span: each, text: \"{col}\"}")
  txt <- unlist(rs_card(own, "plan_col_header")[[1L]]$args$header)
  expect_false("Characteristic" %in% txt)
  expect_false(any(grepl("(N={n})", txt, fixed = TRUE)))
})
