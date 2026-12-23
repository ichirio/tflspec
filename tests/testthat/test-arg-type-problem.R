# .arg_type_problem(): the one place that judges a value by an argument's
# type, and says what the argument takes (the app's fields and
# set_card_arg() call it)

test_that("a value is judged by number, integer, logical and enum types only; the message says what the argument takes", {
  expect_null(.arg_type_problem(3, "number"))
  expect_null(.arg_type_problem("2.5", "number"))
  expect_null(.arg_type_problem(2L, "integer"))
  expect_identical(as.character(.arg_type_problem("abc", "number", "n")), "`n` takes a number, not \"abc\".")
  expect_identical(attr(.arg_type_problem("c", "enum[a|b]"), "enum"), c("a", "b"))
  expect_identical(attr(.arg_type_problem(2.5, "integer"), "kinds"), "integer")
  expect_identical(as.character(.arg_type_problem(2.5, "integer", "digits")), "`digits` takes a whole number, not \"2.5\".")
  expect_match(.arg_type_problem("c", "enum[a|b]"), "takes one of a, b, not \"c\"", fixed = TRUE)
  expect_null(.arg_type_problem("a", "enum[a|b]"))
  expect_match(.arg_type_problem("x", "number|enum[auto|none]"), "a number or one of auto, none", fixed = TRUE)
  expect_null(.arg_type_problem("auto", "number|enum[auto|none]"))
  expect_null(.arg_type_problem("TRUE", "logical"))
  # not judged: another member, R code, !unset, not given
  expect_null(.arg_type_problem("anything", "string"))
  expect_null(.arg_type_problem("abc", "number|string"))
  expect_null(.arg_type_problem(tfl_r("n + 1"), "number"))
  expect_null(.arg_type_problem(tfl_unset(), "number"))
  expect_null(.arg_type_problem(NA, "number"))
  expect_null(.arg_type_problem("", "enum[a|b]"))
  expect_null(.arg_type_problem(NULL, "number"))
  expect_null(.arg_type_problem("abc", NULL))
})
