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
