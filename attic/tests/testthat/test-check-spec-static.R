# Moved out of tests/testthat/test-check-spec-static.R (attic).

test_that("in tfl_check_spec(): the percent form of a template's cell", {
  skip_if_not_installed("haven")
  d <- file.path(withr::local_tempdir(), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  haven::write_xpt(tflspec:::.ai_chr(tflspec::adsl), file.path(d, "adam", "adsl.xpt"))
  .test_study_init(d, adam = "adam", study_id = "CS-1")
  # (its copy of the series, until the AI's study init copies one: plan 22.5)
  file.copy(test_path("fixtures", "ai-init", "series"), file.path(d, "spec"), recursive = TRUE)
  tfl_write_output(tfl_set_report_set(tfl_output("T-DM", "table",
    template = list(name = "demog", args = list(by = "TRT01A", continuous = "AGE", categorical = "SEX")),
    content = list(tfl_item("plan_cells", list(categorical = "{n} ({p:.1%})")))), "SAF"),
    file.path(d, "spec", "outputs", "T-DM.yml"))
  p <- tfl_check_spec(d)
  e <- p[p$level == "error", ]
  expect_true(any(grepl("{n} ({p:.1f%}%)", e$message, fixed = TRUE)))
})

test_that("in tfl_check_spec(): plan_digits() by a variable the template's analyses do not have", {
  skip_if_not_installed("haven")
  d <- file.path(withr::local_tempdir(), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  haven::write_xpt(tflspec:::.ai_chr(tflspec::adsl), file.path(d, "adam", "adsl.xpt"))
  .test_study_init(d, adam = "adam", study_id = "CS-1")
  copy_init_series(d)
  tfl_write_output(tfl_set_report_set(tfl_output("T-DM", "table",
    template = list(name = "demog", args = list(by = "TRT01A", continuous = "AGE", categorical = "SEX")),
    content = list(tfl_item("plan_digits", list(RACE = list(ASIAN = 1))))), "SAF"),
    file.path(d, "spec", "outputs", "T-DM.yml"))
  p <- tfl_check_spec(d)
  e <- p[p$level == "error", ]
  expect_true(any(e$item == "plan_digits(RACE)"))
})
