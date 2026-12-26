# A rate at a time after a group's last follow-up: NE (NE, NE) when that last time was a censoring (nobody is at risk,
# the Kaplan-Meier curve says nothing there), the estimate (0) when it was an event; a time exactly at the last
# follow-up is still its estimate.  Each printed cell against survival::survfit() on the same records
# (the review of the numbers, part 2).  The ARD keeps what cardx gives.

# Control: events at 1, 2, 3, 6 (the last time an event); Drug X: events at 2, 3, 5, a censoring at 8 (the last time
# a censoring), the times in days
ts_late_records <- function(d, control = list(t = c(1, 2, 3, 6), e = c(1L, 1L, 1L, 1L)),
                            drugx = list(t = c(2, 3, 5, 8), e = c(1L, 1L, 1L, 0L))) {
  adsl <- tflspec::adsl
  adtte <- tflspec::adtte
  adsl$TRT01P <- as.character(adsl$TRT01P)
  adtte$TRT01P <- as.character(adtte$TRT01P)
  id <- function(g, n) sort(adsl$USUBJID[adsl$TRT01P == g & adsl$ITTFL == "Y"])[seq_len(n)]
  pick <- c(id("Control", length(control$t)), id("Drug X", length(drugx$t)))
  adsl <- adsl[adsl$USUBJID %in% pick, ]
  adtte <- adtte[adtte$USUBJID %in% pick & adtte$PARAMCD == "PFS", ]
  adtte <- adtte[match(pick, adtte$USUBJID), ]
  adtte$AVAL <- c(control$t, drugx$t)
  adtte$CNSR <- 1L - c(control$e, drugx$e)
  adtte$AVALU <- "DAYS"
  haven::write_xpt(tflspec:::.ai_chr(adsl), file.path(d, "adam", "adsl.xpt"))
  haven::write_xpt(tflspec:::.ai_chr(adtte), file.path(d, "adam", "adtte.xpt"))
  invisible(list(control = control, drugx = drugx))
}

# the cell survfit's own numbers give: "NE (NE, NE)" with nobody at risk and an estimate above 0, else the estimate and limits
ts_late_expected <- function(g, times) {
  fit <- survival::survfit(survival::Surv(t, e) ~ 1, data = data.frame(t = g$t, e = g$e), conf.type = "log-log")
  s <- summary(fit, times = times, extend = TRUE)
  num <- function(x) if (is.na(x)) "NE" else sprintf("%.1f", x * 100)
  vapply(seq_along(times), function(i) {
    if (s$n.risk[i] == 0 && s$surv[i] > 0) return("NE (NE, NE)")
    paste0(num(s$surv[i]), " (", num(s$lower[i]), ", ", num(s$upper[i]), ")")
  }, "")
}

ts_late_cells <- function(times, ...) {
  d <- ts_study()
  recs <- ts_late_records(d, ...)
  ts_report(d, "T-LT", c("param: PFS", "by: TRT01P", "population: ITT", "stats: [rate]", "time_unit: days",
                         paste0("times: [", paste(times, collapse = ", "), "]")))
  r <- ts_build(d, "T-LT")[[1L]]
  tab <- as.data.frame(rtfreporter::plan_apply(r$plan, "table"))
  clean <- function(x) gsub("[[:space:] ]+", " ", trimws(x))
  rows <- vapply(times, function(t) which(grepl(paste0("^", t, " days"), tab$label))[1L], 1L)
  list(recs = recs, ard = r$ard,
       cell = function(g) clean(tab[[g]][rows]))
}

test_that("SR1530 a rate after a last censored time is NE (NE, NE), after a last event it stays 0, at the last time it is the estimate", {
  skip_if_not_installed("haven")
  times <- c(3, 6, 8, 12)
  x <- ts_late_cells(times)
  # (Drug X: n.risk 0 after 8 and 8 is a censoring: NE at 12, its estimate at 8, the time of its last follow-up)
  expect_identical(x$cell("Drug X"), ts_late_expected(x$recs$drugx, times))
  expect_identical(x$cell("Control"), ts_late_expected(x$recs$control, times))
  expect_identical(x$cell("Drug X")[4L], "NE (NE, NE)")
  expect_false(x$cell("Drug X")[3L] == "NE (NE, NE)")
  # (Control's last time is an event: 0 stays, at 6 and after)
  expect_match(x$cell("Control")[2:4], "^0\\.0 ", all = TRUE)
  # (two groups in one row: NE and a number)
  expect_true(x$cell("Drug X")[4L] == "NE (NE, NE)" && x$cell("Control")[4L] != "NE (NE, NE)")
})

test_that("SR1530 the ARD keeps cardx's numbers: the last estimate with 0 at risk", {
  skip_if_not_installed("haven")
  x <- ts_late_cells(c(8, 12))
  v <- function(stat, t) ts_stat(x$ard, "RATE", "Drug X", stat, as.character(t))
  expect_equal(v("n.risk", 12), 0)
  expect_gt(v("estimate", 12), 0)
  expect_equal(v("estimate", 12), v("estimate", 8))
})

test_that("SR1530 a group censored last with ties: one censored subject at the time of the last event", {
  skip_if_not_installed("haven")
  times <- c(5, 7, 9)
  g <- list(t = c(2, 4, 5, 5, 7), e = c(1L, 1L, 1L, 0L, 0L))
  x <- ts_late_cells(times, drugx = g)
  expect_identical(x$cell("Drug X"), ts_late_expected(g, times))
  expect_identical(x$cell("Drug X")[3L], "NE (NE, NE)")
})
