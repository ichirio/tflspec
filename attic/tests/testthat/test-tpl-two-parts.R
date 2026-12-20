# Moved out of tests/testthat/test-tpl-two-parts.R (attic).

# A template SPEC in two parts (`template: {name, analysis:, content:}`) beside the
# flat `args:`, and the analysis set from the report's `population:` field
# (migration batch 0: the machinery, no output change)

tp_study <- function() tfl_read_study_spec(system.file("extdata", "spec-yaml", package = "tflspec"))

# `population`: the report's set (tfl_set_report_set()); `beside`: another set
# the report's data map says beside the template's argument
tp_output <- function(template, population = "SAF", id = "T-9", beside = NULL) {
  o <- tfl_output(id, "table",
             codelists = list(TRT01A = list(list(value = "Drug X"), list(value = "Control"))),
             template = template)
  if (!is.null(population)) o <- tfl_set_report_set(o, population)
  if (!is.null(beside)) o$data <- list(source = "code", population = beside)
  o
}

# The example of a template with its names shared between `analysis:` and `content:`
# (every other name, so both parts are used)
# (a template that declares its parts: each name in its own part)
tp_split <- function(ex, t) {
  parts <- tryCatch(tflspec:::.tpl_get(t, "template:")$parts, error = function(e) NULL)
  keys <- tflspec:::.tpl_part_keys
  part <- vapply(names(ex), function(n) {
    for (p in names(keys)) if (n %in% parts[[p]]) return(keys[[p]])
    NA_character_
  }, "")
  i <- if (anyNA(part)) seq_along(ex) %% 2L == 1L else part == "analysis"
  list(analysis = ex[i], content = ex[!i])
}


test_that("tfl_check_spec(): a template's set argument and the report's own row over its subjects row: an error (A2-T Q6)", {
  mk <- function(args, population = NULL, beside = NULL) {
    tp_output(c(list(name = "ae_pt_freq"), args), population, beside = beside)
  }
  expect_identical(nrow(tflspec:::.check_static_rows(mk(list(population = "SAF")), "T1")), 0L)
  # the template's subjects row (its id) written over with another set
  x <- tfl_template_expand("ae_pt_freq", list(population = "SAF"))
  subj <- Filter(function(a) identical(a$population, "SAF") && is.null(a$subjects_in),
                 c(if (is.null(names(x$data))) x$data, x$ard$analysis_data))[[1L]]$id
  o <- mk(list(population = "SAF"))
  o$ard <- list(analysis_data = list(list(id = subj, from = "ADSL", population = "ITT")))
  p <- tflspec:::.check_static_rows(o, "T1")
  expect_identical(p$level, "error")
  expect_identical(p$item, paste0("data$", subj))
  expect_match(p$message, "the set is written twice: the template argument `population` (SAF) and ",
               fixed = TRUE)
  # the same set there, or a row of its own (another set's denominator): no row
  o$ard$analysis_data[[1L]]$population <- "SAF"
  expect_identical(nrow(tflspec:::.check_static_rows(o, "T1")), 0L)
  o$ard$analysis_data <- list(list(id = "adsl_itt", from = "ADSL", population = "ITT"))
  expect_identical(nrow(tflspec:::.check_static_rows(o, "T1")), 0L)
  # the template's argument and another set beside it (the data map, the
  # canon's place): one report, one message -- the
  # resolve's stop, which tfl_check_spec() says as an error row; no row of
  # the look before the build
  expect_identical(nrow(tflspec:::.check_static_rows(mk(list(population = "ITT"), beside = "SAF"), "T1")), 0L)
  f <- tp_output(list(name = "ae_pt_freq", population = "ITT"), NULL)
  f$data <- list(source = "code", population = "SAF")
  expect_identical(nrow(tflspec:::.check_static_rows(f, "T1")), 0L)
  expect_error(tfl_resolve_output(f, tp_study()), "the set is written twice", fixed = TRUE)
  d <- withr::local_tempdir()
  file.copy(list.files(system.file("extdata", "spec-yaml", package = "tflspec"), full.names = TRUE), d,
            recursive = TRUE)
  tfl_write_output(mk(list(population = "ITT"), beside = "SAF"), file.path(d, "outputs", "T-9.yml"))
  ck <- suppressWarnings(tfl_check_spec(d, output_id = "T-9", adam = FALSE))
  ck <- ck[ck$output_id == "T-9" & grepl("written twice", ck$message, fixed = TRUE), , drop = FALSE]
  expect_identical(ck$level, "error")
  expect_match(ck$message, "the template argument `population` (ITT) and the report's data (SAF)", fixed = TRUE)
  expect_match(ck$message, "write it once, on the report's data", fixed = TRUE)
})

test_that("the look as a template parameter is no warning, and no finding", {
  withr::defer(rm(list = "tp_wide", envir = tflspec:::.tpl_registry))
  expect_no_warning(tfl_template("tp_wide", kind = "table", layout = "summary",
    params = list(tfl_param("population", "SAF"), tfl_param("max_rows", 30L, type = "number")),
    body = function(a, ctx) {
      x <- tfl_template_expand("summary", list(by = "TRT01A", population = a$population, continuous = "AGE"))
      x$content <- c(x$content, list(tfl_item("plan_paginate_rows", list(max_rows = a$max_rows))))
      x
    }))
  expect_identical(setdiff(tfl_test_templates("tp_wide")$status, "no subset"), character(0))
})

test_that("population: not given, it is the report's `population:`", {
  s <- tp_study()
  o <- tp_output(list(name = "ae_pt_freq"), population = "SAF")
  r <- tfl_resolve_output(o, s)
  expect_identical(r$ard$analysis_data[[1L]]$population, "SAF")
  expect_identical(attr(r, "template")$args$population, "SAF")
  expect_false("population" %in% attr(r, "template")$study)
})

test_that("population: args equal to the report's, or the report has none: used, no message", {
  s <- tp_study()
  base <- tfl_resolve_output(tp_output(list(name = "ae_pt_freq")), s)
  same <- tp_output(list(name = "ae_pt_freq", population = "SAF"))
  expect_no_message(r <- tfl_resolve_output(same, s))
  expect_identical(r$content, base$content)
  expect_identical(r$ard, base$ard)
  # the report has no `population:`: the template's is used
  none <- tp_output(list(name = "ae_pt_freq", population = "SAF"),
                    population = NULL)
  expect_identical(tfl_report_set(none), "SAF")
  r <- tfl_resolve_output(none, s)
  expect_identical(r$ard$analysis_data[[1L]]$population, "SAF")
  expect_identical(r$content, base$content)
})

test_that("population: args differing from the report's data's set: written twice, an error (A2-T Q6)", {
  s <- tp_study()
  o <- tp_output(list(name = "ae_pt_freq", population = "ITT"), population = NULL, beside = "SAF")
  expect_error(tfl_resolve_output(o, s), "the set is written twice")
  # the argument alone: built with it
  r <- tfl_resolve_output(tp_output(list(name = "ae_pt_freq", population = "ITT"), population = NULL), s)
  expect_identical(r$ard$analysis_data[[1L]]$population, "ITT")
})

test_that("demog's `population` parameter (A2-T Q2): given on the template, the same report", {
  s <- tp_study()
  ok <- tp_output(list(name = "demog", by = "TRT01A", continuous = "AGE"))
  r <- tfl_resolve_output(ok, s)
  expect_identical(r$ard$analysis_data[[1L]]$population, "SAF")
  own <- tp_output(list(name = "demog", by = "TRT01A", continuous = "AGE", population = "SAF"), population = NULL)
  r2 <- tfl_resolve_output(own, s)
  expect_identical(r2$ard, r$ard)
})
