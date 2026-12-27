# A time_unit step's program on `df`, run: the data after it (its program
# calls the study helper tte_time())
km_unit_run <- function(df, unit, variable = "AVAL") {
  code <- .fig_steps_code(list(list(step = "time_unit", variable = variable, unit = unit)))$code
  env <- new.env(parent = .fig_pkg_env("dplyr"))
  eval(parse(text = .fig_unit_guard()), env)
  eval(parse(text = tfl_helpers_code()), env)
  env$df <- df
  eval(parse(text = code), env)
  env$df
}

test_that("time_unit on AVAL: the time from its unit, AVALU, by tte_time()", {
  # the step is one pipe step on the study helper, not a block of code
  code <- .fig_steps_code(list(list(step = "time_unit", variable = "AVAL", unit = "months")))$code
  expect_true(any(grepl("tte_time(\"months\")", code, fixed = TRUE)))
  expect_false(any(grepl("AVALU|case_when|days_per", code)))
  # another variable: a division by the constant, as before
  oth <- .fig_steps_code(list(list(step = "time_unit", variable = "TRTDURD", unit = "weeks")))$code
  expect_true(any(grepl("TRTDURD / days_per_week", oth, fixed = TRUE)))
  expect_false(any(grepl("tte_time", oth, fixed = TRUE)))
  skip_if_not_installed("dplyr")
  d <- function(aval, avalu) data.frame(AVAL = aval, AVALU = avalu)
  # days -> weeks, months
  expect_equal(km_unit_run(d(c(14, 70), "DAYS"), "weeks")$AVAL, c(2, 10))
  expect_equal(km_unit_run(d(c(30.4375, 365.25), "DAYS"), "months")$AVAL, c(1, 12))
  # months -> months: unchanged
  expect_equal(km_unit_run(d(c(0.59, 23.92), "MONTHS"), "months")$AVAL, c(0.59, 23.92))
  # weeks -> months, years -> months, months -> days
  expect_equal(km_unit_run(d(4, "WEEKS"), "months")$AVAL, 28 / 30.4375)
  expect_equal(km_unit_run(d(c(1, 2.5), "YEARS"), "months")$AVAL, c(12, 30))
  expect_equal(km_unit_run(d(2, "MONTHS"), "days")$AVAL, 60.875)
  # any case; AVALU says the new unit after it
  x <- km_unit_run(d(c(7, 14), c("days", "Days")), "weeks")
  expect_equal(x$AVAL, c(1, 2))
  expect_identical(x$AVALU, c("WEEKS", "WEEKS"))
  # no AVALU: the time in days, as before
  expect_equal(km_unit_run(data.frame(AVAL = c(60.875, 365.25)), "months")$AVAL, c(2, 12))
  expect_equal(km_unit_run(data.frame(AVAL = 21), "weeks")$AVAL, 3)
  # `days` is a unit like the others, not "no conversion": months -> days
  expect_equal(km_unit_run(d(c(1, 2), "MONTHS"), "days")$AVAL, c(30.4375, 60.875))
  # a unit it does not know (or none): stops, a wrong time is the worst
  expect_error(km_unit_run(d(c(1, 2), c("HOURS", "HOURS")), "months"), "AVALU HOURS")
  expect_error(km_unit_run(d(1, NA), "months"), "AVALU is missing")
})

test_that("time_unit on AVAL: two units in the data stop the program", {
  skip_if_not_installed("dplyr")
  d <- function(aval, avalu) data.frame(AVAL = aval, AVALU = avalu)
  expect_error(km_unit_run(d(c(30.4375, 3, 1, 14), c("DAYS", "MONTHS", "YEARS", "WEEKS")), "months"),
               "two or more units")
  expect_error(km_unit_run(d(c(1, 2), c("DAYS", "MONTHS")), "days"), "two or more units")
  # (a parameter's own unit: the step is after the parameter filter)
  both <- d(c(1, 2, 30.4375), c("MONTHS", "MONTHS", "DAYS"))
  both$PARAMCD <- c("OS", "OS", "TTSKIN")
  expect_equal(km_unit_run(both[both$PARAMCD == "OS", ], "days")$AVAL, c(30.4375, 60.875))
  expect_equal(km_unit_run(both[both$PARAMCD == "TTSKIN", ], "months")$AVAL, 1)
  # another variable: a time in days
  expect_equal(km_unit_run(data.frame(TRTDURD = 70, AVALU = "MONTHS"), "weeks", "TRTDURD")$TRTDURD, 10)
})
