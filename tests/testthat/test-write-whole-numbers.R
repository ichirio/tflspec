# A whole number is written as `50`, not `50.0`, and reads back the same.

test_that("a report's whole number is written without a decimal and reads back the same", {
  o <- tfl_output("T-1", "table", template = list(
    name = "tflspec_v1/t_summary", population = "SAF", by = "TRT01A", continuous = "AGE",
    max_rows = 26, min_pct = 2.5))
  f <- withr::local_tempfile(fileext = ".yml")
  tfl_write_output(o, f)
  txt <- readLines(f, warn = FALSE)
  expect_true(any(grepl("^\\s+max_rows: 26$", txt)))
  expect_true(any(grepl("^\\s+min_pct: 2.5$", txt)))
  expect_false(any(grepl("[0-9]\\.0$", txt)))
  back <- tfl_read_output(f)
  expect_equal(back$template$args$max_rows, 26)
  expect_equal(back$template$args$min_pct, 2.5)
})
