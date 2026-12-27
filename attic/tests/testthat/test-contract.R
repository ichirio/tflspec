# Moved out of tests/testthat/test-contract.R (attic).

# ---- 7. tfl_fig_schema() ----------------------------------------------------------

test_that("tfl_fig_schema() of a KM figure and of a waterfall is as recorded", {
  # always: the formals of tflspec's own tfl_fig_<type>() and its catalog
  expect_contract("figschema_km")
  expect_contract("figschema_waterfall")
})

test_that("tfl_fig_schema() whole gives a KM figure's and a waterfall's rows as recorded", {
  # always: the formals of tflspec's own tfl_fig_<type>() and its catalog
  expect_contract("figschema_all")
})
