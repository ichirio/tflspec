# Moved out of tests/testthat/test-codex-v3-1207.R (attic).

test_that("a template's `style:` naming a built-in look of before the series stops, saying where it went (H2)", {
  for (sty in c("tfl_small", "tfl_standard")) {
    e <- tryCatch(tfl_set_report_set(tfl_output("T-9", "table", label = "Demographics",
                             template = list(name = "demog", style = sty, by = "TRT01A")), "SAF"),
                  error = function(e) e)
    expect_s3_class(e, "tflspec_old_form")
    expect_identical(e$form, "template_style_name")
    expect_match(conditionMessage(e), sty, fixed = TRUE)
  }
  expect_match(conditionMessage(tryCatch(
    tfl_output("T-9", "table", template = list(name = "demog", style = "tfl_small")),
    error = function(e) e)), "page_small", fixed = TRUE)
  # (a style of the series is read as it was)
  expect_no_error(tfl_set_report_set(tfl_output("T-9", "table", label = "Demographics",
                             template = list(name = "demog", style = "page_small", by = "TRT01A")), "SAF"))
})
