# t_survival in the series: its files, the template list and the check (SR1415).

test_that("the table is in the series and its copies are the same file", {
  f <- file.path(tfl_series_dir("tflspec_v1"), "templates", "t_survival.yml")
  expect_true(file.exists(f))
  cp <- system.file("extdata", "spec-yaml", "series", "tflspec_v1", "templates", "t_survival.yml", package = "tflspec")
  expect_identical(readLines(cp), readLines(f))
})

test_that("SR1415: the template is among the series' tables and its report passes the check", {
  d <- ts_study()
  ts_report(d, "T-S1", c("param: PFS", "by: TRT01P", "population: ITT"))
  tp <- .series_templates(d)
  expect_true("t_survival" %in% tp$template[tp$series == "tflspec_v1"])
  p <- suppressMessages(tfl_check_spec(d, "T-S1"))
  expect_false(any(p$level %in% "error"))
})
