# The comparison rows: ref_group, compare, ties, strata (SR1421-SR1427).

ts_args <- c("param: PFS", "by: TRT01P", "population: ITT")

test_that("SR1421: without ref_group there are no comparison rows or analyses", {
  d <- ts_study()
  ts_report(d, "T-S8", ts_args)
  r <- ts_build(d, "T-S8")[[1]]
  expect_false(any(c("COX", "LOGRANK") %in% r$ard$analysis_id))
  expect_false(grepl("Hazard ratio", r$rtf, fixed = TRUE))
})

test_that("SR1425: pvalue or compare without ref_group stops and names the argument", {
  d <- ts_study()
  ts_report(d, "T-S9", c(ts_args, "stats: [median, pvalue]"))
  expect_error(ts_build(d, "T-S9"), "ref_group")
  ts_report(d, "T-S9", c(ts_args, "compare: [Drug X]"))
  expect_error(ts_build(d, "T-S9"), "ref_group")
})

test_that("hr in the default stats is silent without ref_group", {
  d <- ts_study()
  ts_report(d, "T-S10", ts_args)
  expect_no_error(ts_build(d, "T-S10"))
})

test_that("SR1422: the control group's cell of a comparison row is empty, the other group has the value", {
  d <- ts_study()
  ts_report(d, "T-S11", c(ts_args, "ref_group: Control", "stats: [hr]"))
  r <- ts_build(d, "T-S11")[[1]]
  expect_equal(ts_stat(r$ard, "COX", "Control", "estimate"), numeric())
  expect_length(ts_stat(r$ard, "COX", "Drug X", "estimate"), 1L)
})

test_that("a group the data does not have in ref_group stops", {
  d <- ts_study()
  ts_report(d, "T-S12", c(ts_args, "ref_group: Nothing"))
  expect_error(ts_build(d, "T-S12"), "Control")
})

test_that("SR1426: strata gives the stratified hazard ratio and log-rank test", {
  d <- ts_study()
  ts_report(d, "T-S13", c(ts_args, "ref_group: Control", "stats: [hr, pvalue]", "strata: [STRATA1]"))
  r <- ts_build(d, "T-S13")[[1]]
  x <- ts_records()
  x$TRT01P <- relevel(x$TRT01P, "Control")
  cx <- survival::coxph(survival::Surv(AVAL, ev) ~ TRT01P + survival::strata(STRATA1), data = x)
  expect_equal(ts_stat(r$ard, "COX", "Drug X", "estimate"), unname(exp(stats::coef(cx))), tolerance = 1e-6)
  sd <- survival::survdiff(survival::Surv(AVAL, ev) ~ TRT01P + survival::strata(STRATA1), data = x)
  expect_equal(ts_stat(r$ard, "LOGRANK", "Drug X", "p.value"), 1 - stats::pchisq(sd$chisq, 1), tolerance = 1e-6)
})

test_that("SR1427: ties changes the Cox model's method", {
  d <- ts_study()
  x <- ts_records()
  x$TRT01P <- relevel(x$TRT01P, "Control")
  for (ties in c("efron", "breslow", "exact")) {
    ts_report(d, "T-S14", c(ts_args, "ref_group: Control", "stats: [hr]", paste("ties:", ties)))
    r <- ts_build(d, "T-S14")[[1]]
    cx <- survival::coxph(survival::Surv(AVAL, ev) ~ TRT01P, data = x, ties = ties)
    expect_equal(ts_stat(r$ard, "COX", "Drug X", "estimate"), unname(exp(stats::coef(cx))), tolerance = 1e-6, info = ties)
  }
})

test_that("SR1422: stats of the comparisons only keep the control group's column, empty", {
  d <- ts_study()
  cols <- function(x) lengths(regmatches(x, gregexpr("(N=", x, fixed = TRUE)))
  ts_report(d, "T-S17", c(ts_args, "ref_group: Control", "stats: [hr, pvalue]"))
  ts_report(d, "T-S18", c(ts_args, "ref_group: Control", "stats: [events, hr]"))
  r <- ts_build(d, c("T-S17", "T-S18"))
  expect_identical(cols(r[["T-S17"]]$rtf), 2L)
  expect_identical(cols(r[["T-S18"]]$rtf), 2L)
})

test_that("an hr or a rate the report chose, with no ref_group or no times, stops and says what to give", {
  d <- ts_study()
  ts_report(d, "T-S19", c(ts_args, "stats: [median, hr]"))
  ts_report(d, "T-S20", c(ts_args, "stats: [median, rate]"))
  expect_error(ts_build(d, "T-S19"), "hr needs ref_group")
  expect_error(ts_build(d, "T-S20"), "rate needs times")
})
