# t_response and t_survival without records (SR1544, SR1545): the table prints
# its `empty_text` alone, as every table template (3-1-13); no subject with a
# record is not no response.  The package's fictional data.

rse_text <- "No observations meet the reporting criteria."
rse_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("cardx")
  skip_if_not_installed("survival")
  skip_if_not_installed("haven")
}
rse_run <- function(d, id, name, lines, codelists = character()) {
  ts_report(d, id, lines, name = name, more = codelists)
  r <- ts_build(d, id)[[1L]]
  r$sentence <- grepl(rse_text, r$rtf, fixed = TRUE)
  r$head <- grepl("(N=", r$rtf, fixed = TRUE)
  r
}
rse_page <- function(r) as.data.frame(suppressMessages(rtfreporter::plan_apply(r$plan, "table")))
rse_groups <- c("codelists:", "  TRT01P:", "    - {value: Control}", "    - {value: Drug X}")
rse_resp <- c("  AVALC:", paste0("    - {value: ", c("CR", "PR", "SD", "PD", "NE"), "}"))
rse_none <- c(records = "where: !r AVAL < -99", subjects = "subject_where: !r AGE > 500")

test_that("SR1544: t_response of no record of the parameter, or no subject, prints the sentence alone, with comparisons too", {
  rse_skip()
  d <- ts_study()
  base <- c("param: BOR", "by: TRT01P", "population: ITT")
  cmp <- c("ref_group: Control", "stats: [rate, diff, odds_ratio, pvalue, categories]")
  for (w in names(rse_none)) for (cl in list(character(), c(rse_groups, rse_resp))) {
    r <- rse_run(d, "R-1", "t_response", c(base, rse_none[[w]], cmp), cl)
    expect_true(r$sentence, info = w)
    expect_false(r$head, info = w)
  }
  expect_true(rse_run(d, "R-1", "t_response", c(base, rse_none[["records"]]))$sentence)
})

test_that("SR1544: records without a responder are records: the table, and `responders` that no record has stops", {
  rse_skip()
  d <- ts_study()
  base <- c("param: BOR", "by: TRT01P", "population: ITT")
  r <- rse_run(d, "R-1", "t_response", c(base, "where: !r AVALC == \"PD\""), c(rse_groups, rse_resp))
  expect_false(r$sentence)
  expect_true(r$head)
  # one group alone with records: the other's stay 0
  r <- rse_run(d, "R-1", "t_response", c(base, "where: !r TRT01P == \"Control\""), c(rse_groups, rse_resp))
  expect_false(r$sentence)
  expect_identical(ts_stat(r$ard, "ANY_RECORD", "Drug X", "n"), 0)
  expect_error(rse_run(d, "R-1", "t_response", c(base, "responders: [CR, Pr]")), "`responders`: Pr is not a value of AVALC")
})

test_that("SR1544: `empty_text` empty: t_response keeps its layout, the counts 0", {
  rse_skip()
  d <- ts_study()
  r <- rse_run(d, "R-1", "t_response", c("param: BOR", "by: TRT01P", "population: ITT", rse_none[["records"]], "empty_text: \"\""),
               c(rse_groups, rse_resp))
  expect_false(r$sentence)
  expect_true(r$head)
  p <- rse_page(r)
  expect_identical(p$Control[p$label %in% c("Responders, n (%)", "CR", "PR")], c("0", "0", "0"))
})

test_that("SR1545: t_survival of no record of the parameter, or no subject, prints the sentence alone, with comparisons too", {
  rse_skip()
  d <- ts_study()
  base <- c("param: OS", "by: TRT01P", "population: ITT")
  cmp <- c("ref_group: Control", "times: [6, 12]", "stats: [events, censored, median, quartiles, range, rate, hr, pvalue]")
  for (w in names(rse_none)) for (cl in list(character(), rse_groups)) {
    r <- rse_run(d, "S-1", "t_survival", c(base, rse_none[[w]], cmp), cl)
    expect_true(r$sentence, info = w)
    expect_false(r$head, info = w)
  }
  expect_true(rse_run(d, "S-1", "t_survival", c(base, rse_none[["records"]]))$sentence)
  # one group alone with records is a table
  r <- rse_run(d, "S-1", "t_survival", c(base, "where: !r TRT01P == \"Control\""), rse_groups)
  expect_false(r$sentence)
  expect_true(r$head)
})

test_that("SR1545: the program names cardx's Kaplan-Meier function; with records its ARD is cardx's own", {
  rse_skip()
  d <- ts_study()
  ts_report(d, "S-1", c("param: OS", "by: TRT01P", "population: ITT"))
  code <- paste(tfl_ard_code(tfl_read_study_spec(d), output_id = "S-1"), collapse = "\n")
  expect_match(code, "ard_or_none\\(\\s*cardx::ard_survival_survfit,\\s*variables = TRT01P")
  h <- new.env()
  eval(parse(text = tfl_helpers_code()), h)
  x <- data.frame(TRT01P = rep(c("A", "B"), each = 5L), AVAL = as.numeric(1:10), CNSR = rep(c(0, 1), 5L))
  own <- cardx::ard_survival_survfit(x, variables = TRT01P, y = "survival::Surv(AVAL, CNSR == 0)", probs = 0.5)
  got <- h$ard_or_none(x, cardx::ard_survival_survfit, variables = TRT01P, y = "survival::Surv(AVAL, CNSR == 0)", probs = 0.5)
  expect_equal(as.data.frame(got), as.data.frame(own), ignore_attr = TRUE)
  expect_identical(nrow(h$ard_or_none(x[0L, ], cardx::ard_survival_survfit, variables = TRT01P,
                                      y = "survival::Surv(AVAL, CNSR == 0)", probs = 0.5)), 0L)
})
