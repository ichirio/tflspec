# Branches of the study's setup and program files (G5-1, G5-3) that no other
# test reaches: the company's setup seed with no setup code, the attached
# packages of odd calls, a copied template whose retired source is gone,
# the defaults.yml blocks kept, a report's own value read by a template.  Fictional data only.

# ---- the setup programs and values ------------------------------------------------

test_that("company_setup.R with no setup code of the company: the header alone", {
  code <- tfl_setup_program("company_setup", meta = list(study_id = "STUDY-X"),
                            standards = list(setup_code = NULL), date = as.Date("2026-01-01"))
  expect_match(code[1L], "^# The company's code \\(")
  expect_identical(code[length(code)], "")
  expect_length(code, 4L)
  # (tflspec's own setup code, the study's id in it)
  own <- tfl_setup_program("company_setup", meta = list(study_id = "STUDY-X"), date = as.Date("2026-01-01"))
  expect_gte(length(own), 4L)
})

test_that("the attached packages: base::library() is read, a call of a call is not", {
  v <- tfl_setup_values(c("base::library(dplyr)", "f <- function() identity", "f()(require(tidyr))"))
  expect_identical(v$attached, c("dplyr", "tidyr"))
})

# ---- a template reads a report's own value -------------------------------------------

test_that("a template's output.<key> reads the report's own value, none when it has none", {
  o <- spec_output("table", "T-1", label = "Demographics")
  expect_identical(.tpl_study_read1("output.label", output = o), "Demographics")
  expect_null(.tpl_study_read1("output.label", output = NULL))
  expect_null(.tpl_study_read1("output.page.missing", output = o))
})
