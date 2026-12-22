# tflspec#1462 point 6: a variable a report shows as rows, columns or pages
# (its by, strata, variables) is put in the order of its numeric partner
# (AVISIT by AVISITN) when it has no code list: a step of the analysis data,
# after the report's own derive, so the data the user's code sees stay text.

op_env <- function() {
  e <- new.env()
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = e)
  e
}

op_bv <- function(extra = character()) {
  c("id: T-1", "kind: table", "label: Vital signs by visit",
    "template:", "  name: tflspec_v1/t_by_visit", "  population: SAF", "  from: ADVS",
    "  param: [SYSBP]", "  by: [TRT01A]", extra)
}

test_that("order_levels(one_to_one = TRUE): the named variables in their partner's order; others as they are", {
  e <- op_env()
  d <- data.frame(AVISIT = c("Week 4", "Baseline", "Week 12", "Week 8", "Week 4"),
                  AVISITN = c(4, 0, 12, 8, 4),
                  PARAM = c("ALT", "AST", "ALT", "AST", "ALT"), PARAMN = c(2, 1, 2, 1, 2),
                  stringsAsFactors = FALSE)
  r <- e$order_levels(d, "AVISIT", one_to_one = TRUE)
  expect_identical(levels(r$AVISIT), c("Baseline", "Week 4", "Week 8", "Week 12"))
  # not named: as it is (the order belongs where the variable is used)
  expect_identical(r$PARAM, d$PARAM)
  # a text made by a derive has no partner: as it is
  d$SEV2 <- d$PARAM
  expect_identical(e$order_levels(d, "SEV2", one_to_one = TRUE)$SEV2, d$SEV2)
})

test_that("a partner that is not one to one leaves the order and says so", {
  e <- op_env()
  d <- data.frame(AVISIT = c("Week 4", "Baseline", "Week 12", "Week 8"),
                  AVISITN = c(4, 0, 4, 8), stringsAsFactors = FALSE)
  expect_message(r <- e$order_levels(d, "AVISIT", one_to_one = TRUE),
                 "AVISIT is not put in the order of AVISITN")
  expect_identical(r$AVISIT, d$AVISIT)
  d$AVISITN <- c(4, 0, 12, NA)
  expect_message(r <- e$order_levels(d, "AVISIT", one_to_one = TRUE), "not one number")
  expect_identical(r$AVISIT, d$AVISIT)
  d$AVISITN <- c(4, 0, 12, 12)
  expect_message(e$order_levels(d, "AVISIT", one_to_one = TRUE), "not one number")
})

test_that("the program orders the visits after the derive, only where the report shows them", {
  skip_if_not_installed("haven")
  d <- withr::local_tempdir()
  bds_study(d)
  f <- file.path(d, "spec", "outputs", "T-1.yml")
  writeLines(op_bv(c("data:", "  - id: rec_sub", "    derive: !r 'AVISIT = sub(\"CYCLE \", \"C\", AVISIT)'")), f)
  st <- tfl_read_study_spec(d)
  tfl_write_output(tfl_template_to_spec(tfl_read_output(f), st), f)
  code <- suppressMessages(tfl_ard_code(tfl_read_study_spec(d), output_id = "T-1", save = FALSE, part = "all"))
  txt <- paste(code, collapse = "\n")
  step <- regmatches(txt, regexpr("[|]>\n  order_levels\\(c\\([^)]*\\), one_to_one = TRUE\\)", txt))
  expect_length(step, 1L)
  expect_match(step, "AVISIT", fixed = TRUE)
  # the values it analyses (AVAL) are not categories: not named
  expect_false(grepl("AVAL", step, fixed = TRUE))
  # the report's derive comes first
  derive_at <- regexpr("mutate(AVISIT = ", txt, fixed = TRUE)
  expect_gt(derive_at, 0L)
  expect_gt(regexpr(step, txt, fixed = TRUE), derive_at)
})

test_that("the data check names a partner that is not one to one, for a variable the report shows", {
  skip_if_not_installed("haven")
  d <- withr::local_tempdir()
  bds_study(d)
  vs <- tflspec:::.ai_chr(bds_advs())
  vs$AVISITN[vs$AVISIT == "CYCLE 3 DAY 1"] <- vs$AVISITN[vs$AVISIT == "CYCLE 2 DAY 1"][1L]
  vs$PARAMN <- 1
  haven::write_xpt(vs, file.path(d, "adam", "advs.xpt"))
  f <- file.path(d, "spec", "outputs", "T-1.yml")
  writeLines(op_bv(), f)
  ck <- suppressMessages(suppressWarnings(tfl_check_spec(d)))
  row <- ck[ck$item == "data ADVS AVISIT", , drop = FALSE]
  expect_identical(nrow(row), 1L)
  expect_identical(row$level, "warning")
  expect_match(row$message, "not one to one", fixed = TRUE)
  # PARAM is in the data with its partner not one to one, but the report does not show it
  expect_identical(sum(ck$item == "data ADVS PARAM"), 0L)
})
