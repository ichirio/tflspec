# Moved out of tests/testthat/test-data-read.R (attic).

test_that("a template report written as a code SPEC: its set on the subjects definition (A2-T)", {
  d <- system.file("extdata", "spec-yaml", package = "tflspec")
  s <- tfl_read_study_spec(d)
  o <- tfl_set_report_set(tfl_output("T-9", "table",
                  template = list(name = "demog", by = "TRT01A", continuous = "AGE")), "SAF")
  b <- tfl_template_to_spec(o, s)
  expect_null(b$common$population)
  ad <- b$ard$analysis_data
  subj <- Filter(function(e) identical(toupper(e$from), "ADSL") && is.null(e$subjects_in) && is.null(e$code), ad)
  expect_true(length(subj) >= 1L)
  expect_true(all(vapply(subj, function(e) identical(e$population, "SAF"), NA)))
  expect_identical(tfl_report_set(b), "SAF")
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f))
  tfl_write_output(b, f)
  txt <- readLines(f)
  expect_true("data:" %in% txt)
  expect_false(any(grepl("analysis_data", txt)))
  expect_identical(tfl_report_set(tfl_read_output(f)), "SAF")
})
