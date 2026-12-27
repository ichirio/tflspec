# Moved out of tests/testthat/test-review-c-1206.R (attic).

test_that("rows on a style that cannot be read in the folder are said in _not_converted (M1 of the review)", {
  s <- rc_study()
  o <- tfl_set_report_set(tfl_output("T-9", "table", label = "Demographics",
                  template = list(name = "demog", by = "TRT01A", continuous = "AGE")), "SAF")
  o$page <- list(header = list(`7` = list(left = "A body line")))
  sh <- suppressWarnings(suppressMessages(tfl_sheets_from_spec(s, list(`T-9` = o))))
  to <- withr::local_tempdir()
  r <- suppressWarnings(suppressMessages(tfl_yaml_from_sheets(sh, to, overwrite = TRUE)))
  expect_true(any(grepl("style could not be read|no copy of the series", r$not_converted$reason)))
})
