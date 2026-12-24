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
