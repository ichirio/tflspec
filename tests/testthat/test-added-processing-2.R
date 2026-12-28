# The ordinary cases of inst/validation/added-processing/cases.yml, helper-added-processing.R

test_that("a report on a second- or third-level template that adds processing has plain R's numbers, by its program and by the direct run", {
  ap_expect(c("2", "3"))
})
