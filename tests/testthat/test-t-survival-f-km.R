# SR1429: the table's numbers are f_km's summary table's for the same
# endpoint and study: N, events, median, hazard ratio, p-value.

test_that("SR1429: t_survival and f_km give the same ARD numbers, also with strata and ties", {
  skip_if_not_installed("ggsurvfit")
  d <- ts_study()
  for (ex in list(character(), c("strata: [STRATA1]", "ties: exact"))) {
    base <- c("param: PFS", "by: TRT01P", "population: ITT", "ref_group: Control", ex)
    ts_report(d, "T-F1", c(base, "stats: [events, median, hr, pvalue]"))
    ts_report(d, "F-F1", c(base, "summary_stats: [n, events, median_ci, hr_ci, pvalue]", "from: ADTTE", "subject_from: ADSL"),
              name = "f_km", kind = "figure", more = "content: []")
    r <- ts_build(d, c("T-F1", "F-F1"))
    a <- r[["T-F1"]]$ard
    b <- r[["F-F1"]]$ard
    expect_equal(ts_stat(a, "KM", "Control", "estimate", "0.5"), ts_stat(b, "KM", "Control", "estimate"))
    expect_equal(ts_stat(a, "KM", "Drug X", "estimate", "0.5"), ts_stat(b, "KM", "Drug X", "estimate"))
    for (stat in c("estimate", "conf.low", "conf.high")) {
      expect_equal(ts_stat(a, "COX", "Drug X", stat), ts_stat(b, "COX", "Drug X", stat, by_level = TRUE), info = stat)
    }
    expect_equal(ts_stat(a, "LOGRANK", "Drug X", "p.value"), ts_stat(b, "LOGRANK", "Drug X", "p.value", by_level = TRUE))
    expect_equal(ts_stat(a, "STATUS", "Drug X", "n", "Events"), ts_stat(b, "EVENTS", "Drug X", "n"))
  }
})

test_that("SR1419, SR1429: a median, quartile or rate not reached is NE for each missing value alone, as f_km shows it", {
  skip_if_not_installed("ggsurvfit")
  d <- ts_study()
  ts_ne_records(d)
  base <- c("param: PFS", "by: TRT01P", "population: ITT", "ref_group: Control", "time_unit: days")
  ts_report(d, "T-NE", c(base, "stats: [median, quartiles, rate]", "times: [20]"))
  ts_report(d, "F-NE", c(base, "summary_stats: [median_ci]", "from: ADTTE", "subject_from: ADSL"),
            name = "f_km", kind = "figure", more = "content: []")
  r <- ts_build(d, c("T-NE", "F-NE"))
  rows <- tflspec:::.kms_rows(r[["F-NE"]]$ard, "median_ci", list(km = "KM", events = "EVENTS", cox = "COX", logrank = "LOGRANK"),
                              tflspec:::.kms_labels)
  rtf <- r[["T-NE"]]$rtf
  # the median of Control: no estimate, a lower limit of 3 and no upper one -- the same text in both
  txt <- vapply(rows[-1L], function(x) x[[2L]], "")
  names(txt) <- vapply(rows[-1L], function(x) x[[1L]], "")
  expect_identical(unname(txt[["Control"]]), "NE (3.0, NE)")
  expect_identical(unname(txt[["Drug X"]]), "2.5 (1.0, NE)")
  expect_true(grepl("2.5 (1.0, NE)", rtf, fixed = TRUE))
  expect_true(grepl("NE (3.0, NE)", rtf, fixed = TRUE))
  # the first quartile: NE with the lower limit 1; the third: no limit at all
  expect_true(grepl("NE (1.0, NE)", rtf, fixed = TRUE))
  expect_true(grepl("NE (NE, NE)", rtf, fixed = TRUE))
  # a rate with an estimate and no limits (Drug X at 20 days: all four had the event): each value alone, not a blank cell
  expect_true(grepl("0.0% (NE, NE)", rtf, fixed = TRUE))
})
