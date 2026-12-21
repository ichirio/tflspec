# The generic `call` piece / `plot.add` (issue #34): the writer rules, the
# `!r` round trip, validation, output order and the design doc's examples.

# ---- writer rules -----------------------------------------------------------

test_that("numbers, logicals, NULL and Inf write as R literals", {
  expect_equal(tflspec:::.fig_arg_code(3), "3")
  expect_equal(tflspec:::.fig_arg_code(0.5), "0.5")
  expect_equal(tflspec:::.fig_arg_code(-Inf), "-Inf")
  expect_equal(tflspec:::.fig_arg_code(Inf), "Inf")
  expect_equal(tflspec:::.fig_arg_code(TRUE), "TRUE")
  expect_equal(tflspec:::.fig_arg_code(FALSE), "FALSE")
  expect_equal(tflspec:::.fig_arg_code(NULL), "NULL")
})

test_that("a string is quoted (escaped) unless it is an expression", {
  expect_equal(tflspec:::.fig_arg_code("text"), '"text"')
  expect_equal(tflspec:::.fig_arg_code("AVAL"), '"AVAL"')
  expect_equal(tflspec:::.fig_arg_code("AVAL", expr = TRUE), "AVAL")
  expect_equal(tflspec:::.fig_arg_code("a \"quote\""), '"a \\"quote\\""')
})

test_that("!r is raw R, verbatim, and parses", {
  r <- tfl_r("vars(PARAM)")
  expect_s3_class(r, "tfl_r")
  expect_equal(tflspec:::.fig_arg_code(r), "vars(PARAM)")
  expect_equal(tflspec:::.fig_arg_code(tfl_r("NA")), "NA")
})

test_that("a sequence writes as c(), even of length 1", {
  expect_equal(tflspec:::.fig_arg_code(list("a")), 'c("a")')
  expect_equal(tflspec:::.fig_arg_code(list("a", "b")), 'c("a", "b")')
  expect_equal(tflspec:::.fig_arg_code(list(0.25, 0.5, 1, 2, 4)), "c(0.25, 0.5, 1, 2, 4)")
})

test_that("a map without fn writes as a named vector, quoting non-syntactic names", {
  expect_equal(tflspec:::.fig_arg_code(list(a = 1, b = "x")), 'c(a = 1, b = "x")')
  expect_equal(tflspec:::.fig_arg_code(list(`Drug A` = "red", B = "blue")),
               'c("Drug A" = "red", B = "blue")')
})

test_that("a map with fn writes as a nested call, package-qualified when asked", {
  expect_equal(tflspec:::.fig_build_call(list(fn = "element_blank")), "element_blank()")
  expect_equal(tflspec:::.fig_build_call(list(fn = "element_text", args = list(face = "bold"))),
               'element_text(face = "bold")')
  code <- tflspec:::.fig_build_call(list(fn = "f", package = "somepkg", pos = list(1, 2)))
  expect_equal(code, "somepkg::f(1, 2)")
})

test_that("strings inside aes/vars are expressions", {
  code <- tflspec:::.fig_build_call(list(fn = "aes", args = list(x = "AVISIT", label = "n")))
  expect_equal(code, "aes(x = AVISIT, label = n)")
  code2 <- tflspec:::.fig_build_call(list(fn = "vars", pos = list("PARAM")))
  expect_equal(code2, "vars(PARAM)")
})

test_that("pos comes before args, in order; data and aes come first", {
  spec <- list(fn = "f", data = "sm", aes = list(x = "AVISIT"), pos = list(1, 2), args = list(z = 3))
  expect_equal(tflspec:::.fig_build_call(spec), "f(data = sm, aes(x = AVISIT), 1, 2, z = 3)")
})

test_that("a call outside ggplot2 is package-qualified and noted as needed", {
  res <- tflspec:::.fig_call_code(list(fn = "geom_point", package = "notapkg"))
  expect_equal(res$call, "notapkg::geom_point()")
  expect_equal(res$pkgs, "notapkg")
})

test_that("ggsurvfit/patchwork calls are bare and added to library()", {
  res <- tflspec:::.fig_call_code(list(fn = "add_quantile", package = "ggsurvfit",
                                       args = list(y_value = 0.5, linetype = "dotted")))
  expect_equal(res$call, 'add_quantile(y_value = 0.5, linetype = "dotted")')
  expect_equal(res$libs, "ggsurvfit")
})

test_that("a bad call does not parse and errors at generation time", {
  expect_error(tflspec:::.fig_call_code(list(fn = "f", args = list(bad = tfl_r("f(")))))
})

# ---- YAML round trip ---------------------------------------------------------

# ---- validation ---------------------------------------------------------------

# ---- output order -------------------------------------------------------------

# ---- design doc examples (non-patchwork) ---------------------------------------

