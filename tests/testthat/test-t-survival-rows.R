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

test_that("a default report, with the median and the rate both, builds its ARD without a warning", {
  d <- ts_study()
  ts_report(d, "T-S2Q", c(ts_args, "ref_group: Control", "times: [6, 12]"))
  r <- ts_build(d, "T-S2Q", warnings = TRUE)[[1]]
  expect_identical(r$warnings, character())
  # the rows of both are there: the median's and each time's, the same limits
  expect_true(all(c("KM", "RATE", "COX") %in% r$ard$analysis_id))
  expect_false(any(r$ard$stat_name[r$ard$analysis_id == "RATE"] %in% c("conf.level", "conf.type")))
  expect_true(any(r$ard$stat_name[r$ard$analysis_id == "RATE"] == "conf.low"))
  # and each time point keeps its n.risk and std.error, for every group and time
  rate <- r$ard[r$ard$analysis_id == "RATE", ]
  groups <- unique(vapply(rate$group1_level, function(z) if (length(z)) as.character(z[[1L]]) else "", ""))
  groups <- groups[nzchar(groups)]
  expect_true(length(groups) >= 2L)
  for (g in groups) for (st in c("n.risk", "std.error")) {
    v <- ts_stat(rate, "RATE", g, st)
    expect_identical(length(v), 2L, info = paste(g, st))
    expect_false(anyNA(v), info = paste(g, st))
  }
})

test_that("SR1417: stats chooses the blocks and their order", {
  d <- ts_study()
  ts_report(d, "T-S3", c(ts_args, "ref_group: Control", "rows: [median, quartiles, events, pvalue]"))
  r <- ts_build(d, "T-S3")[[1]]
  at <- function(x) regexpr(x, r$rtf, fixed = TRUE)[[1L]]
  expect_true(at("Median (95% CI)") > 0 && at("Median (95% CI)") < at("Events"))
  expect_true(at("Events") < at("p-value"))
  expect_true(at("25th percentile") > 0 && at("75th percentile") > at("25th percentile"))
  expect_false(grepl("HR (95% CI)", r$rtf, fixed = TRUE))
  expect_false(grepl("Censored", r$rtf, fixed = TRUE))
})

test_that("SR1417: range gives the smallest and the largest time, a censored one with a +, also tied with an event", {
  d <- ts_study()
  ts_range_records(d)
  ts_report(d, "T-S4", c(ts_args, "rows: [range]", "time_unit: days", "formats: {median: 0}"))
  r <- ts_build(d, "T-S4")[[1]]
  # Control: 1 (an event and a censoring at 1: the event first), the largest 5 is a censoring tied with an event
  expect_true(grepl("1 to 5+", r$rtf, fixed = TRUE))
  # Drug X: the smallest, 2, is a censoring; the largest, 6, an event
  expect_true(grepl("2+ to 6", r$rtf, fixed = TRUE))
  expect_true(grepl("Min to max", r$rtf, fixed = TRUE))
})

test_that("SR1420: the rate rows are at the times given, in the time unit", {
  d <- ts_study()
  ts_report(d, "T-S5", c(ts_args, "rows: [rate]", "times: [3, 9]", "time_unit: months"))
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

test_that("SR1488: formats and conf_level change the decimals and the interval's name", {
  d <- ts_study()
  ts_report(d, "T-S7", c(ts_args, "ref_group: Control", "rows: [median, hr, pvalue]", "conf_level: 0.9",
                         "formats: {pvalue: 2, hr: 3}"))
  r <- ts_build(d, "T-S7")[[1]]
  expect_true(grepl("Median (90% CI)", r$rtf, fixed = TRUE))
  expect_true(grepl("HR (90% CI)", r$rtf, fixed = TRUE))
  hr <- ts_stat(r$ard, "COX", "Drug X", "estimate")
  expect_true(grepl(sprintf("%.3f", hr), r$rtf, fixed = TRUE))
})

test_that("SR1417 SR1435: the old name `stats` stops and names `rows`", {
  d <- ts_study()
  ts_report(d, "T-OLD", c(ts_args, "stats: [median]"))
  expect_error(ts_build(d, "T-OLD"), "`stats` is no longer read: write `rows`", fixed = TRUE)
  ts_report(d, "T-OLD2", c("population: ITT", "by: TRT01P", "stats: [median]"), name = "t_summary")
  expect_error(ts_build(d, "T-OLD2"), "has no argument stats", fixed = TRUE)
})

test_that("SR1417: the events and the censored asked for are rows with 0 too: nobody, everybody, one group of two", {
  skip_if_not_installed("cardx")
  d <- ts_study()
  base <- c("param: OS", "by: TRT01P", "population: ITT", "ref_group: Control", "rows: [events, censored, median, hr, pvalue]")
  run <- function(where, lines = base) {
    ts_report(d, "S-0", c(lines, paste0("where: !r ", where)))
    r <- ts_build(d, "S-0")[[1L]]
    p <- as.data.frame(suppressMessages(rtfreporter::plan_apply(r$plan, "table")))
    rownames(p) <- make.unique(as.character(p$label))
    p[c("Control", "Drug X")]
  }
  # nobody has an event: nothing to estimate or to test
  p <- run("CNSR == 1")
  expect_identical(unname(unlist(p["Events", ])), c("0", "0"))
  expect_match(unlist(p["Censored", ]), "^[1-9]")
  expect_identical(unname(unlist(p["Median (95% CI)", ])), c("NE (NE, NE)", "NE (NE, NE)"))
  expect_identical(trimws(unlist(p["HR (95% CI)", "Drug X"])), "NE (NE, NE)")
  expect_identical(trimws(unlist(p["p-value", ])), c(Control = "", `Drug X` = "NE"))
  # everybody has one
  p <- run("CNSR == 0")
  expect_identical(unname(unlist(p["Censored", ])), c("0", "0"))
  expect_match(unlist(p["Events", ]), "^[1-9]")
  # one group of two has none
  p <- run("CNSR == 1 | TRT01P == \"Drug X\"")
  expect_identical(p["Events", "Control"], "0")
  expect_match(p["Events", "Drug X"], "^[1-9]")
  # one asked for alone is one row
  p <- run("CNSR == 1", sub("events, censored", "censored", base))
  expect_false("Events" %in% rownames(p))
})
