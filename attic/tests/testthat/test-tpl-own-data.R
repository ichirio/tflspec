# Moved out of tests/testthat/test-tpl-own-data.R (attic).

test_that("no own steps (the layout km), or a table template: as before", {
  d <- system.file("extdata", "spec-yaml", package = "tflspec")
  s <- tfl_read_study_spec(d)
  o <- tfl_output("F-9", "figure",
                  template = list(name = "km", by = "TRT01A"))
  ro <- tfl_resolve_output(o, s)
  ex <- tfl_template_expand("km", list(by = "TRT01A"))
  expect_identical(length(ro$data$steps), length(ex$data$steps))
  expect_true(attr(ro, "template")$ok)
})
