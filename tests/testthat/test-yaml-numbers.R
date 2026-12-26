# A number written without quotes where the slot is a text: read as written
# (#1459, SR1363).  Values people write: versions, study and protocol
# numbers, report ids, code list values.

yn_study <- function(root) {
  d <- ep_study(root)
  y <- readLines(file.path(d, "study.yml"), encoding = "UTF-8")
  y <- sub("^study_id: .*", "study_id: 0123", y)
  writeLines(c(y, "tokens:", "  VER: 1.10", "  PROTOCOL: 007", "  CUT: 2026-12-22"),
             file.path(d, "study.yml"))
  writeLines(c("id: 14.10", "kind: table", "label: 1.10",
               "template:", "  name: tflspec_v1/t_dm_baseline", "  continuous: [AGE]", "  categorical: [SEX]",
               "tokens:", "  DRAFT: 0123",
               "page:", "  rtf_page: {margin_top_in: 1.50}", "  footnotes:", "    1: {left: 14.10}",
               "codelists:", "  SEX:", "    - {value: 010, label: 1.10}"),
             file.path(d, "spec", "outputs", "14.10.yml"))
  d
}

test_that("an id, label, token, footnote and code list text written as 14.10, 1.10, 0123 or 007 is read as written (#1459)", {
  skip_if_not_installed("haven")
  d <- yn_study(withr::local_tempdir())
  o <- tfl_read_output(file.path(d, "spec", "outputs", "14.10.yml"))
  expect_identical(o$id, "14.10")
  expect_identical(o$label, "1.10")
  expect_identical(o$tokens$DRAFT, "0123")
  expect_identical(o$page$footnotes[[1L]]$left, "14.10")
  expect_identical(o$codelists$SEX[[1L]]$value, "010")
  expect_identical(o$codelists$SEX[[1L]]$label, "1.10")
  # (a number where a number is meant stays one)
  expect_identical(o$page$rtf_page$margin_top_in, 1.5)
  s <- tfl_read_study_spec(d)$study
  expect_identical(s$study_id, "0123")
  expect_identical(s$tokens$VER, "1.10")
  expect_identical(s$tokens$PROTOCOL, "007")
  expect_null(attributes(s$tokens$VER))
})

test_that("a text read from an unquoted number is written back quoted, and read the same again (#1459)", {
  skip_if_not_installed("haven")
  d <- yn_study(withr::local_tempdir())
  f <- file.path(d, "spec", "outputs", "14.10.yml")
  o <- tfl_read_output(f)
  g <- tempfile(fileext = ".yml")
  tfl_write_output(o, g)
  txt <- readLines(g, encoding = "UTF-8")
  expect_true(any(grepl("^id: ['\"]14.10['\"]$", txt)))
  expect_identical(tfl_read_output(g)$tokens, o$tokens)
  expect_identical(tfl_read_output(g)$id, "14.10")
})

test_that("a number that prints as written stays a number in a file that also has a text number (a template's x_angle: 0)", {
  skip_if_not_installed("haven")
  d <- ep_study(withr::local_tempdir())
  f <- file.path(d, "spec", "outputs", "X-f_box.yml")
  y <- readLines(f)
  y <- sub("^label: .*", "label: 1.10", y)
  writeLines(c(y[!grepl("^  x_angle:", y)][1:3], "template:", "  name: tflspec_v1/f_box", "  x_angle: 0"), f)
  o <- tfl_read_output(f)
  expect_identical(o$label, "1.10")
  expect_identical(o$template$args$x_angle, 0L)
})

test_that("a key named label inside a content card's arguments is a column, not a text slot (plan_columns widths)", {
  skip_if_not_installed("haven")
  d <- ep_study(withr::local_tempdir())
  f <- file.path(d, "spec", "outputs", "X-t_dm_baseline.yml")
  y <- readLines(f)
  writeLines(c(sub("^label: .*", "label: 1.10", y), "content:",
               "  - plan_columns: {widths: {label: 3.0, .values: 1.5}}"), f)
  o <- tfl_read_output(f)
  expect_identical(o$label, "1.10")
  w <- o$content[[1L]]$args$widths
  expect_identical(w$label, 3)
  expect_identical(w$.values, 1.5)
})

test_that("the id of a report in toc.yml, of a row of data.yml and of a content item is read as written", {
  read <- function(...) {
    f <- withr::local_tempfile(fileext = ".yml")
    writeLines(c(...), f)
    tflspec:::.yaml_read_file(f)
  }
  toc <- read("outputs:", "  - {id: 14.10, label: 2.0}")
  expect_identical(toc$outputs[[1L]], list(id = "14.10", label = "2.0"))
  d <- read("records:", "  - {id: 010, dataset: ADAE, label: 1.0}",
            "groups:", "  - {id: DOSE, label: 1.0, levels: [{level: 0.50, where: a}]}")
  expect_identical(d$records[[1L]][c("id", "label")], list(id = "010", label = "1.0"))
  expect_identical(d$groups[[1L]]$label, "1.0")
  expect_identical(d$groups[[1L]]$levels[[1L]]$level, "0.50")
  o <- read("content:", "  - plan_columns: {widths: {label: 3.0}}", "    id: 010")
  expect_identical(o$content[[1L]]$id, "010")
  expect_identical(o$content[[1L]]$plan_columns$widths$label, 3)
})

test_that("SR1363 a code list's codes written without quotes (001, 1.0) are read as written in every form: a report's list, codes:, the study's list", {
  skip_if_not_installed("haven")
  d <- ep_study(withr::local_tempdir())
  f <- file.path(d, "spec", "outputs", "cz.yml")
  writeLines(c("id: CZ", "kind: table", "label: CZ", "template:", "  name: tflspec_v1/t_summary", "  population: SAF",
               "codelists:", "  SITEID: [001, 002]", "  W: [1.0, 2.50]", "  N: [1, 2]", "  SEX: {list: SEX, codes: [010, 020]}"), f)
  cl <- tfl_read_output(f)$codelists
  val <- function(x) vapply(x, function(e) e$value, "")
  expect_identical(val(cl$SITEID), c("001", "002"))
  expect_identical(val(cl$W), c("1.0", "2.50"))
  expect_identical(cl$SEX$codes, list("010", "020"))
  # (a number where a number is meant stays one: the codes 1 and 2, as before)
  expect_identical(unname(unlist(lapply(cl$N, function(e) e$value))), 1:2)
  # (the study's own list)
  writeLines(c("codelists:", "  SITEID: [001, 002]", "  W: [1.0]"), file.path(d, "spec", "defaults.yml"))
  st <- tfl_read_study_spec(d)$codelists
  expect_identical(st$SITEID, c("001", "002"))
  expect_identical(st$W, "1.0")
  # (written back, the form stays)
  out <- file.path(d, "spec", "outputs", "cz-back.yml")
  tfl_write_output(tfl_read_output(f), out)
  back <- tfl_read_output(out)$codelists
  expect_identical(val(back$SITEID), c("001", "002"))
  expect_identical(back$SEX$codes, list("010", "020"))
  expect_identical(val(back$W), c("1.0", "2.50"))
})

test_that("SR1363 numeric codes in the data still match the codes 1 and 2 of a code list", {
  skip_if_not_installed("haven")
  d <- ep_study(withr::local_tempdir())
  ap <- file.path(d, "adam", "adsl.xpt")
  a <- haven::read_xpt(ap)
  a$NUMGRP <- rep(c(1, 2), length.out = nrow(a))
  haven::write_xpt(a, ap)
  f <- file.path(d, "spec", "outputs", "cz-num.yml")
  writeLines(c("id: CZN", "kind: table", "label: CZN", "template:", "  name: tflspec_v1/t_summary", "  population: SAF",
               "  by: [NUMGRP]", "  categorical: [SEX]", "codelists:", "  NUMGRP: [1, 2]"), f)
  rtf <- suppressMessages(suppressWarnings(tfl_run_output("CZN", dir = d)))
  expect_true(file.exists(rtf))
})

test_that("SR1363 the levels of a column written in a report (plan_levels, an analysis' levels and groups) are read as written", {
  skip_if_not_installed("haven")
  d <- ep_study(withr::local_tempdir())
  f <- file.path(d, "spec", "outputs", "cz-lv.yml")
  writeLines(c("id: CZL", "kind: table", "label: CZL", "template:", "  name: tflspec_v1/t_summary", "  population: SAF",
               "analysis:", "  - id: X", "    dataset: ADSL", "    method: categorical", "    variables: [SITEID]",
               "    levels: [001, 002, 3]", "    groups: {SITEID: [001, 1.0]}",
               "content:", "  - plan_levels:", "      SITEID: [001, 002, 3]", "      OTHER: {order: [010, 1.0]}"), f)
  o <- tfl_read_output(f)
  an <- o$ard$analyses[[1L]]
  expect_identical(an$levels, c("001", "002", "3"))
  expect_identical(unlist(an$groups$SITEID), c("001", "1.0"))
  pl <- o$content[[1L]]$args
  expect_identical(pl$SITEID, c("001", "002", "3"))
  expect_identical(unlist(pl$OTHER$order), c("010", "1.0"))
})
