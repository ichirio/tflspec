# Moved out of tests/testthat/test-study-tokens.R (attic).

test_that("a study made by .test_study_init() carries the sample standard's tokens and checks clean", {
  skip_if_not_installed("haven")
  d <- file.path(withr::local_tempdir(), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  haven::write_xpt(tflspec:::.ai_chr(tflspec::adsl), file.path(d, "adam", "adsl.xpt"))
  .test_study_init(d, adam = "adam", study_id = "CS-1")
  s <- tfl_read_study_spec(d)
  expect_identical(s$options$tokens$COMPANY, "Sample Pharma")
  expect_identical(s$options$tokens$STATUS, "DRAFT")
  expect_identical(sum(grepl("^tokens:", readLines(file.path(d, "spec", "options.yml")))), 1L)
  o <- tfl_set_report_set(tfl_output("T-DM", "table", label = "Demographics",
                  template = list(name = "demog", by = "TRT01A", continuous = "AGE", categorical = "SEX")), "SAF")
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-DM.yml"))
  ck <- tfl_check_spec(d)
  expect_identical(sum(grepl("has no value", ck$message)), 0L)
})
