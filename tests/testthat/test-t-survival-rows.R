# The rows t_survival makes, and the order and the text of their blocks
# (SR1417-SR1420, SR1428, SR1430).

ts_args <- c("param: PFS", "by: TRT01P", "population: ITT")

test_that("SR1415, SR1417, SR1424: the default stats make events, censored, median, rate and hr rows, in blocks", {
  d <- ts_study()
  ts_report(d, "T-S2", c(ts_args, "ref_group: Control", "times: [6, 12]"))
  r <- ts_build(d, "T-S2")[[1]]
  for (txt in c("Subjects, n (%)", "Events", "Censored", "Time to event (months)", "Median (95% CI)",
                "Time to event rate, % (95% CI)", "6 months", "12 months", "Hazard ratio vs Control",
                "HR (95% CI)")) {
    expect_true(grepl(txt, r$rtf, fixed = TRUE), info = txt)
  }
  expect_false(grepl("p-value", r$rtf, fixed = TRUE))
  expect_false(grepl("25th percentile", r$rtf, fixed = TRUE))
  expect_true(regexpr("Median (95% CI)", r$rtf, fixed = TRUE) < regexpr("HR (95% CI)", r$rtf, fixed = TRUE))
})

test_that("SR1417: stats chooses the blocks and their order", {
  d <- ts_study()
  ts_report(d, "T-S3", c(ts_args, "ref_group: Control", "stats: [median, quartiles, events, pvalue]"))
  r <- ts_build(d, "T-S3")[[1]]
  at <- function(x) regexpr(x, r$rtf, fixed = TRUE)[[1L]]
  expect_true(at("Median (95% CI)") > 0 && at("Median (95% CI)") < at("Events"))
  expect_true(at("Events") < at("p-value"))
  expect_true(at("25th percentile") > 0 && at("75th percentile") > at("25th percentile"))
  expect_false(grepl("HR (95% CI)", r$rtf, fixed = TRUE))
  expect_false(grepl("Censored", r$rtf, fixed = TRUE))
})

test_that("range is not in the table yet, and says so", {
  d <- ts_study()
  ts_report(d, "T-S4", c(ts_args, "stats: [median, range]"))
  expect_error(ts_build(d, "T-S4"), "range is not in t_survival yet")
})

test_that("SR1420: the rate rows are at the times given, in the time unit", {
  d <- ts_study()
  ts_report(d, "T-S5", c(ts_args, "stats: [rate]", "times: [3, 9]", "time_unit: months"))
  r <- ts_build(d, "T-S5")[[1]]
  expect_true(grepl("3 months", r$rtf, fixed = TRUE) && grepl("9 months", r$rtf, fixed = TRUE))
  expect_false(grepl("12 months", r$rtf, fixed = TRUE))
})

test_that("SR1428, SR1430: labels and param_label change the text of the rows and headings", {
  d <- ts_study()
  ts_report(d, "T-S6", c(ts_args, "ref_group: Control", "param_label: Progression-free survival",
                         "labels: {events: Subjects with an event, median: Median time, hr_head: Ratio of hazards}"))
  r <- ts_build(d, "T-S6")[[1]]
  for (txt in c("Progression-free survival (months)", "Subjects with an event", "Median time", "Ratio of hazards")) {
    expect_true(grepl(txt, r$rtf, fixed = TRUE), info = txt)
  }
  expect_false(grepl("Hazard ratio vs", r$rtf, fixed = TRUE))
})

test_that("formats and conf_level change the decimals and the interval's name", {
  d <- ts_study()
  ts_report(d, "T-S7", c(ts_args, "ref_group: Control", "stats: [median, hr, pvalue]", "conf_level: 0.9",
                         "formats: {pvalue: 2, hr: 3}"))
  r <- ts_build(d, "T-S7")[[1]]
  expect_true(grepl("Median (90% CI)", r$rtf, fixed = TRUE))
  expect_true(grepl("HR (90% CI)", r$rtf, fixed = TRUE))
  hr <- ts_stat(r$ard, "COX", "Drug X", "estimate")
  expect_true(grepl(sprintf("%.3f", hr), r$rtf, fixed = TRUE))
})
