# Moved out of tests/testthat/test-spec-old-forms.R (attic).

test_that("study.yml series_settings: stops in both readers, as an old form of its keys", {
  d <- withr::local_tempdir()
  write_study_yml(d, c("study_id: S-1", "series_settings:", "  demo_v1: {max_rows: 25}"))
  expect_error(tfl_read_study_spec(d), "demo_v1: move these values into", class = "tflspec_spec_keys")
  expect_error(tflspec:::.tr_study(d, "tfl_tpl()"), "demo_v1: move these values into",
               class = "tflspec_spec_keys")
  e <- tryCatch(tflspec:::.tr_study(list(series_settings = list(a_v1 = list())), "tfl_tpl()"),
                error = function(e) e)
  expect_s3_class(e, c("tflspec_spec_keys", "tflspec_spec_form"))
  expect_match(conditionMessage(e), "a_v1: move", fixed = TRUE)
  expect_identical(e$problems$form, "series_settings")
})

test_that("an old built-in style name stops with the new name, wherever a style is looked up", {
  # a series template lookup: the new name by kind, bare or after a series
  expect_error(tflspec:::.template_file("tflspec_v1/tfl_small"), "tfl_small.*page_small, style_table.*page_small")
  expect_error(tflspec:::.template_file("tflspec_v1/tfl_standard"),
               "tfl_standard.*page_standard, style_table.*page_standard.*style_figure")
  expect_error(tflspec:::.template_file("tfl_small"), "page_small")
  e <- tryCatch(tflspec:::.template_file("tflspec_v1/tfl_small"), error = function(e) e)
  expect_s3_class(e, "tflspec_old_form")
  expect_identical(e$form, "old_style_name")
  # what the page-only styles do not hold
  expect_match(conditionMessage(e), "plan_paginate_rows` 42", fixed = TRUE)
  expect_match(conditionMessage(e), "font size", fixed = TRUE)
  # a registry template's `style` argument (demog's), the kind says the one name
  t <- tflspec:::.tpl_get("demog", "x")
  o <- list(id = "T-1", kind = "table", template = list(name = "demog", args = list(style = "tfl_standard")))
  expect_error(tflspec:::.registry_style(o, t), "tfl_standard.*page_standard, style_table")
  o$template$args$style <- "tfl_small"
  expect_error(tflspec:::.registry_style(o, t), "tfl_small.*page_small, style_table.*plan_paginate_rows")
})
