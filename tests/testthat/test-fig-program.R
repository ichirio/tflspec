# The numbers a figure's R arguments give (.schema_r_numbers())

test_that("numbers by base R's functions of numbers are typed numbers", {
  rn <- tflspec:::.schema_r_numbers
  expect_equal(rn(tfl_r("seq(0.05, 0.95, by = 0.05)")), seq(0.05, 0.95, by = 0.05))
  expect_equal(rn(tfl_r("range(c(0.25, 0.5, 1, 2, 4))")), c(0.25, 4))
  expect_equal(rn(tfl_r("rev(log10(c(1, 10, 100)))")), c(2, 1, 0))
  expect_null(rn(tfl_r("range(AVAL)")))
  expect_null(rn(tfl_r("seq(0, 1, by = step)")))
  expect_null(rn(tfl_r("seq(0, 1, bogus = 2)")))
})
