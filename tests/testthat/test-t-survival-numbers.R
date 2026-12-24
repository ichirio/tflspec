# The numbers of the table against survival's own functions, each run apart
# from the template (the median, the quartiles, the rates, the hazard ratio
# with its interval, the log-rank p-value, the counts).

test_that("the counts, medians, quartiles and rates are survival's", {
  d <- ts_study()
  ts_report(d, "T-N1", c("param: PFS", "by: TRT01P", "population: ITT", "stats: [events, censored, median, quartiles, rate]",
                         "times: [6, 12]"))
  r <- ts_build(d, "T-N1")[[1]]
  x <- ts_records()
  fit <- survival::survfit(survival::Surv(AVAL, ev) ~ TRT01P, data = x, conf.type = "log-log")
  q <- stats::quantile(fit, probs = c(0.25, 0.5, 0.75), conf.int = TRUE)
  s <- summary(fit, times = c(6, 12), extend = TRUE)
  for (g in levels(x$TRT01P)) {
    i <- which(levels(x$TRT01P) == g)
    expect_equal(ts_stat(r$ard, "STATUS", g, "n", "Events"), sum(x$ev[x$TRT01P == g]), info = g)
    expect_equal(ts_stat(r$ard, "KM", g, "estimate", "0.5"), unname(q$quantile[i, "50"]), info = g)
    expect_equal(ts_stat(r$ard, "KM", g, "estimate", "0.25"), unname(q$quantile[i, "25"]), info = g)
    expect_equal(ts_stat(r$ard, "KM", g, "estimate", "0.75"), unname(q$quantile[i, "75"]), info = g)
    expect_equal(ts_stat(r$ard, "KM", g, "conf.low", "0.5"), unname(q$lower[i, "50"]), info = g)
    expect_equal(ts_stat(r$ard, "RATE", g, "estimate", "6"), s$surv[s$strata == paste0("TRT01P=", g)][1L], tolerance = 1e-6, info = g)
    expect_equal(ts_stat(r$ard, "RATE", g, "estimate", "12"), s$surv[s$strata == paste0("TRT01P=", g)][2L], tolerance = 1e-6, info = g)
  }
})

test_that("the hazard ratio, its interval and the log-rank p-value are survival's, with three groups too", {
  d <- ts_study()
  # (a third group made of the first half of Drug X's records)
  adtte <- tflspec::adtte
  adsl <- tflspec::adsl
  adsl$TRT01P <- as.character(adsl$TRT01P)
  adtte$TRT01P <- as.character(adtte$TRT01P)
  third <- sort(adsl$USUBJID[adsl$TRT01P == "Drug X"])[1:30]
  adsl$TRT01P[adsl$USUBJID %in% third] <- "Drug Y"
  adtte$TRT01P[adtte$USUBJID %in% third] <- "Drug Y"
  haven::write_xpt(tflspec:::.ai_chr(adsl), file.path(d, "adam", "adsl.xpt"))
  haven::write_xpt(tflspec:::.ai_chr(adtte), file.path(d, "adam", "adtte.xpt"))
  ts_report(d, "T-N2", c("param: PFS", "by: TRT01P", "population: ITT", "ref_group: Control", "stats: [hr, pvalue]"))
  r <- ts_build(d, "T-N2")[[1]]
  x <- merge(adtte[adtte$PARAMCD == "PFS", setdiff(names(adtte), "TRT01P")],
             adsl[adsl$ITTFL == "Y", c("USUBJID", "TRT01P")], by = "USUBJID")
  x$ev <- as.integer(x$CNSR == 0)
  for (g in c("Drug X", "Drug Y")) {
    y <- x[x$TRT01P %in% c("Control", g), ]
    y$TRT01P <- stats::relevel(factor(y$TRT01P), "Control")
    cx <- survival::coxph(survival::Surv(AVAL, ev) ~ TRT01P, data = y)
    ci <- exp(stats::confint(cx))
    expect_equal(ts_stat(r$ard, "COX", g, "estimate"), unname(exp(stats::coef(cx))), tolerance = 1e-6, info = g)
    expect_equal(ts_stat(r$ard, "COX", g, "conf.low"), unname(ci[1L, 1L]), tolerance = 1e-6, info = g)
    expect_equal(ts_stat(r$ard, "COX", g, "conf.high"), unname(ci[1L, 2L]), tolerance = 1e-6, info = g)
    sd <- survival::survdiff(survival::Surv(AVAL, ev) ~ TRT01P, data = y)
    expect_equal(ts_stat(r$ard, "LOGRANK", g, "p.value"), 1 - stats::pchisq(sd$chisq, 1), tolerance = 1e-6, info = g)
  }
})

test_that("a median of 2.5 prints as 3: half rounds up, as in every table (not R's round(), which gives 2)", {
  d <- ts_study()
  adsl <- tflspec::adsl
  adtte <- tflspec::adtte
  pick <- c(sort(adsl$USUBJID[adsl$TRT01P == "Control" & adsl$ITTFL == "Y"])[1:4],
            sort(adsl$USUBJID[adsl$TRT01P == "Drug X" & adsl$ITTFL == "Y"])[1:4])
  adsl <- adsl[adsl$USUBJID %in% pick, ]
  adtte <- adtte[adtte$USUBJID %in% pick, ]
  adtte$AVAL[adtte$PARAMCD == "PFS"] <- ave(seq_len(sum(adtte$PARAMCD == "PFS")), adtte$TRT01P[adtte$PARAMCD == "PFS"], FUN = seq_along)
  adtte$CNSR[adtte$PARAMCD == "PFS"] <- 0L
  haven::write_xpt(tflspec:::.ai_chr(adsl), file.path(d, "adam", "adsl.xpt"))
  haven::write_xpt(tflspec:::.ai_chr(adtte), file.path(d, "adam", "adtte.xpt"))
  ts_report(d, "T-N3", c("param: PFS", "by: TRT01P", "population: ITT", "stats: [median]", "formats: {median: 0}"))
  r <- ts_build(d, "T-N3")[[1]]
  expect_equal(ts_stat(r$ard, "KM", "Control", "estimate", "0.5"), 2.5)
  expect_true(grepl("[^0-9.]3 \\(", r$rtf))
  expect_false(grepl("[^0-9.]2 \\(", r$rtf))
})
