# Moved out of tests/testthat/test-codelist-ref.R (attic).

test_that("a template that adds codes to a reference: the code SPEC writes the list in place, and says so", {
  skip_on_cran()
  d <- clr_study(clr_trt)
  st <- tfl_read_study_spec(d)
  demog <- function(levels) {
    tfl_set_report_set(tfl_output("T-9", "table", codelists = list(SEX = list(list = "SEX")),
               template = list(name = "demog", by = "TRT01A", continuous = "AGE", categorical = "SEX",
                 categorical_levels = list(SEX = levels))), "SAF")
  }
  expect_message(cs <- tfl_template_to_spec(demog(c("F", "M", "U")), st),
                 "T-9: the template adds codes to SEX, a reference to the study's list SEX", fixed = TRUE)
  expect_identical(vapply(cs$codelists$SEX, `[[`, "", "value"), c("F", "M", "U"))
  # (the template's codes all in the list: the reference stays, nothing said)
  msgs <- character()
  cs2 <- withCallingHandlers(tfl_template_to_spec(demog(c("M", "F")), st), message = function(m) {
    msgs <<- c(msgs, conditionMessage(m))
    invokeRestart("muffleMessage")
  })
  expect_identical(cs2$codelists$SEX, list(list = "SEX"))
  expect_false(any(grepl("adds codes", msgs, fixed = TRUE)))
})
