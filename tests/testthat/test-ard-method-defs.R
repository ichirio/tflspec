# The ARD rules a definition says, not a name test in the code (#1180):
# the function catalog's shape and program_call, the methods' form and
# blank_as_missing.

test_that("SR0921 SR0922 the function catalog says what a function takes and what a program calls instead", {
  f <- tfl_ard_functions(installed = FALSE)
  expect_identical(f$shape[f$call == "cards::ard_total_n"], "data")
  expect_identical(tflspec:::.ard_fn_col("cards::ard_total_n", "shape"), "data")
  expect_identical(f$program_call[f$call == "cards::ard_stack_hierarchical"], "ard_hierarchical_or_none")
  expect_identical(tflspec:::.ard_fn_col("cards::ard_summary", "program_call"), "")
})

test_that("SR0923 SR0924 a method says its form and whether a blank text is missing", {
  m <- tfl_ard_methods()
  k <- function(x) match(x, m$method)
  expect_identical(tflspec:::.method_form(m, k("subjects"), "(subjects)"), "subjects")
  expect_identical(tflspec:::.method_form(m, k("custom"), "(code)"), "code")
  expect_identical(tflspec:::.method_form(m, k("continuous"), "cards::ard_summary"), "")
  expect_true(tflspec:::.method_says(m, k("categorical"), "blank_as_missing"))
  expect_false(tflspec:::.method_says(m, k("dichotomous"), "blank_as_missing"))
  # (a company's catalog says its own; one with no such column keeps the built-in's)
  own <- m
  own$blank_as_missing[k("categorical")] <- ""
  expect_false(tflspec:::.method_says(own, k("categorical"), "blank_as_missing"))
  old <- m[setdiff(names(m), c("form", "blank_as_missing"))]
  expect_true(tflspec:::.method_says(old, k("categorical"), "blank_as_missing"))
})

test_that("SR0924 a method with its own name but form subjects writes the subject flag, not its call text", {
  m <- tfl_ard_methods()
  m$call[m$method == "subjects"] <- "(anyone)"
  k <- match("subjects", m$method)
  expect_identical(tflspec:::.method_form(m, k, "(anyone)"), "subjects")
  expect_true(tflspec:::.takes_fmt_fun("(anyone)", "subjects"))
  expect_false(tflspec:::.takes_fmt_fun("(anyone)"))
})
