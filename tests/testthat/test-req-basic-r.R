# Basic checks of requirements no test named (chapter 3).  Fictional data only.

test_that("SR0680 a study's changed values: in its copy of series.yml are the defaults of all its reports; a report's own value stays", {
  src <- withr::local_tempdir()
  file.copy(system.file("series", "tflspec_v1", package = "tflspec"), src, recursive = TRUE)
  st <- file.path(withr::local_tempdir(), "STUDY-V")
  dir.create(file.path(st, "spec", "outputs"), recursive = TRUE)
  writeLines(c("spec_version: 3", "study_id: STUDY-V"), file.path(st, "study.yml"))
  writeLines(tflspec:::.rounding_yaml("sas"), file.path(st, "spec", "options.yml"))
  invisible(copy_series_templates(st, series = "tflspec_v1", dir = src))
  made <- function(tpl, ...) {
    o <- tfl_output("T-1", "table", content = list(),
                    template = list(name = paste0("tflspec_v1/", tpl),
                                    args = list(population = "SAF", ...)))
    capture.output(str(tfl_resolve_output(o, tfl_read_study_spec(st)), max.level = NA, give.attr = FALSE))
  }
  # (the label of the missing row: t_summary shows it in the argument, t_hierarchy in its page_by step)
  shown <- function(x, text) any(grepl(text, x, fixed = TRUE))
  hier <- function(...) made("t_hierarchy", by = "TRT01A", hierarchy = c("AEBODSYS", "AEDECOD"), page_by = "SEX", ...)
  # the series' value, as it is copied
  expect_false(shown(made("t_summary", by = "TRT01A", categorical = "SEX"), "Not recorded"))
  # the study changes it in its copy: two reports of different templates take it
  f <- file.path(st, "spec", "series", "tflspec_v1", "series.yml")
  writeLines(sub("missing_label: Missing", "missing_label: Not recorded", readLines(f), fixed = TRUE), f)
  expect_true(shown(made("t_summary", by = "TRT01A", categorical = "SEX"), "Not recorded"))
  expect_true(shown(hier(), "Not recorded"))
  # a report that writes its own value keeps it
  own <- made("t_summary", by = "TRT01A", categorical = "SEX", missing_label = "Unknown")
  expect_true(shown(own, "Unknown"))
  expect_false(shown(own, "Not recorded"))
  own <- hier(missing_label = "Unknown")
  expect_true(shown(own, "Unknown"))
  expect_false(shown(own, "Not recorded"))
})
