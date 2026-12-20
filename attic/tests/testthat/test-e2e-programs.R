# Moved out of tests/testthat/test-e2e-programs.R (attic).

test_that("param_change writes the same step for PARAMCD and AVISIT", {
  x <- tfl_template_expand("param_change", list(population = "SAF", data = "ADVS", by = "TRT01A"))
  dv <- as.character(x$ard$analysis_data[[2L]]$derive)
  # (the ARD's by is the code, PARAMCD; its text is plan_labels()', canon 1.42)
  expect_match(dv, "PARAMCD = reorder_by(PARAMCD, PARAMN)", fixed = TRUE)
  expect_match(dv, "AVISIT = reorder_by(AVISIT, AVISITN)", fixed = TRUE)
})
