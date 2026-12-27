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

test_that("ancova writes the parameter, visit, reference arm and arm variable quoted", {
  for (v in qc_values) {
    qc_expect("ancova", list(population = "SAF", data = "ADVS", param = v, visit = v, ref = v), v)
  }
})

test_that("lab_abnormal writes the levels, parameters and normal value quoted", {
  for (v in qc_values) {
    qc_expect("lab_abnormal", list(population = "SAF", levels = c(v, "HIGH"), params = v,
                                   baseline_normal = TRUE, baseline_value = v), v)
  }
})

test_that("pk_conc writes the row and BLQ labels quoted", {
  for (v in qc_values) {
    qc_expect("pk_conc", list(population = "SAF", blq = "BLQFL == \"Y\"", summary_label = v,
                              blq_label = v, subject = v), v)
  }
})

test_that("shift writes the missing and Total labels, levels and parameter names quoted", {
  for (v in qc_values) {
    qc_expect("shift", list(population = "SAF", missing_label = v, total_label = v), v)
    qc_expect("shift", list(population = "SAF", worst = c(v, "HIGH"),
                            worst_by = stats::setNames(list("LOW, HIGH"), v)), v)
    qc_expect("lab_shift", list(population = "SAF", visit = v, params = v), v)
  }
})

test_that("ae_eair, ae_max_grade and km_table write their labels quoted", {
  for (v in qc_values) {
    qc_expect("ae_eair", list(population = "SAF", overall = v), v)
    qc_expect("ae_max_grade", list(population = "SAF", grade_levels = c(v, "2"), overall = v), v)
    qc_expect("km_table", list(by_levels = c("A", "B"), median_label = v, time_prefix = v), v)
  }
})

test_that("param_change and orr write the parameters, visits and responders quoted", {
  for (v in qc_values) {
    qc_expect("param_change", list(population = "SAF", data = "ADLB", by = "TRT01A", params = v, visits = v), v)
    qc_expect("orr", list(population = "SAF", responders = v, param = v, ci_method = v), v)
  }
})
