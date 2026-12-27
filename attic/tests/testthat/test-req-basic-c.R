# Moved out of tests/testthat/test-req-basic-c.R (attic).

test_that("SR0212 tfl_template_routes() says where each argument's value comes from", {
  r <- tfl_template_routes(rbc_demog(), rbc_study())
  expect_s3_class(r, "data.frame")
  expect_true(all(c("param", "value", "route") %in% names(r)))
  # the report SPEC's own values are "own"; one it does not give comes from the template
  expect_identical(r$route[r$param == "by"], "own")
  expect_identical(r$route[r$param == "continuous"], "own")
  expect_identical(r$route[r$param == "total"], "template")
  # a study-standard route says its key
  expect_true(any(startsWith(r$route, "study:")))
})
