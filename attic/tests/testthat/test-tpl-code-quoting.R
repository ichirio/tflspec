# Moved out of tests/testthat/test-tpl-code-quoting.R (attic).

test_that("the missing-level code and the copy hints quote what they are given", {
  for (v in qc_values) {
    code <- .tpl_demog_missing_code("adsl_sub", c(v, "SEX"), label = v)
    expect_true(v %in% qc_strings(parse(text = code)))
    expect_true(v %in% qc_strings(parse(text = .tpl_missing_level_code("adsl_sub", c(v, "SEX")))))
    expect_true(v %in% qc_strings(parse(text = .study_copy_hint(v, v))))
    hint <- sub("^.* again with ", "", .study_series_copy_hint(v, v, template = v))
    expect_true(v %in% qc_strings(parse(text = hint)))
  }
})

test_that("normal values give the same code as before", {
  x <- tfl_template_expand("ancova", list(population = "SAF", data = "ADVS", param = "SYSBP",
                                          visit = "CYCLE 2 DAY 1", ref = "Drug Y"))
  expect_identical(as.character(x$ard$analysis_data[[2L]]$where),
                   "PARAMCD == \"SYSBP\" & AVISIT == \"CYCLE 2 DAY 1\"")
  expect_match(x$ard$analyses[[3L]]$code, "ref <- \"Drug Y\"", fixed = TRUE)
})
