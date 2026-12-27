# Moved out of tests/testthat/test-no-name-branches.R (attic).

test_that("the analysis set is no study reference by name (A2-T): the template's set parameter is", {
  expect_false("population" %in% names(.tpl_study_by_name))
  # (which parameter it is comes from the template: choices "populations")
  expect_identical(.tpl_set_param("demog"), "population")
})
