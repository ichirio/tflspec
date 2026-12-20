# Moved out of tests/testthat/test-tpl-registry-frozen.R (attic).



# canon 11-29 -- the old R registry takes no new template; a template is
# removed when a series YAML layout or report template replaces it; this list
# only shrinks.
test_that("the registry holds exactly the frozen list of templates", {
  frozen <- c(
    "ae_eair", "ae_max_grade", "ae_overview", "ae_pt_freq", "ancova", "demog",
    "disposition", "forest_hr", "hierarchical", "km", "km_table", "lab_abnormal",
    "lab_shift", "listing", "mean_ci", "mean_se", "orr", "param_change", "pk_conc",
    "shift", "stat_block", "stf_t02_demog", "summary", "waterfall"
  )
  expect_identical(sort(ls(.tpl_registry)), sort(frozen))
})
