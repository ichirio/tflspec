# Moved out of tests/testthat/test-check-spec-coverage.R (attic).

test_that("a report that cannot be resolved: a content error with no item; a known template: none", {
  d <- cv_study()
  cv_put(d, tfl_output("T-1", "table",
                       template = list(name = "no_such_template", args = list())))
  p <- tfl_check_spec(d, adam = FALSE)
  e <- cv_rows(p, "content", "")
  expect_identical(nrow(e), 1L)
  expect_identical(e$output_id, "T-1")
  expect_identical(e$level, "error")
  expect_match(e$message, "no template 'no_such_template'", fixed = TRUE)
  expect_identical(tfl_check_reports(p)$level, "ERROR")
  # a template of the series the study's copy has not got
  o <- cv_table()
  o$template <- list(name = "tflspec_v1/no_such_style")
  cv_put(d, o)
  e <- cv_rows(tfl_check_spec(d, adam = FALSE), "content", "")
  expect_identical(e$level, "error")
  expect_match(e$message, "no_such_style", fixed = TRUE)
  # the case next to them: a known template, a known layer
  cv_put(d, tfl_set_report_set(tfl_output("T-1", "table",
                       template = list(name = "demog", args = list(by = "TRT01A", continuous = "AGE",
                                                                   categorical = "SEX"))), "SAF"))
  expect_identical(nrow(cv_rows(tfl_check_spec(d, adam = FALSE), "content", "")), 0L)
  cv_put(d, cv_table())
  expect_identical(nrow(tfl_check_spec(d, adam = FALSE)), 0L)
})
