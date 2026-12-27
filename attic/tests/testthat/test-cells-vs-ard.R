# Moved out of tests/testthat/test-cells-vs-ard.R (attic).

test_that("a report's categorical count cell naming p25 stops at the run, naming T-9", {
  d <- cv_study()
  e <- expect_error(cv_run(d, cv_demog(count_cell = "{n} ({p25})")))
  expect_match(conditionMessage(e), "Report T-9")
  expect_match(conditionMessage(e), "{p25}", fixed = TRUE)
})

test_that("the bundled demog defaults pass", {
  d <- cv_study()
  expect_s3_class(cv_run(d, cv_demog()), "table_plan")
})

test_that("a statistic the study adds (ard_statistics.yml): read, in the program's tfl_stats, a cell using it runs", {
  d <- cv_study()
  f <- file.path(d, "spec", "series", "tflspec_v1", "ard_statistics.yml")
  st <- tfl_read_ard_statistics(f)
  add <- st[st$statistic == "cv", , drop = FALSE]
  add$statistic <- "mad"
  add$label <- "Median absolute deviation"
  add$fun <- "function(x) stats::mad(x)"
  tfl_write_ard_statistics(rbind(st, add), f)
  o <- cv_demog(cells = list(n = "{N}", MAD = "{mad}"))
  # (read from the study's copy, no option or argument given)
  stdy <- tfl_read_study_spec(d)
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-9.yml"))
  code <- tfl_ard_code(stdy, output_id = "T-9", save = FALSE)
  expect_true(any(grepl("tfl_stats <- list(", code, fixed = TRUE)))
  expect_true(any(grepl("mad", code[grepl("tfl_stats", code, fixed = TRUE)], fixed = TRUE)) ||
                any(grepl("stats::mad", code, fixed = TRUE)))
  # a cell using it is not stopped
  expect_s3_class(cv_run(d, o), "table_plan")
})
