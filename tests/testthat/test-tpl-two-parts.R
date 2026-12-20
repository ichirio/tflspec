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
