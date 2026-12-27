# Moved out of tests/testthat/test-sheets-memo.R (attic).

test_that("a template registered in the session is a miss", {
  d <- .memo_study()
  tflspec:::.sheets_memo_clear()
  tflspec:::.sheets_of_study(d)
  n <- .memo_runs()
  nm <- "memo_test_template"
  on.exit(rm(list = nm, envir = tflspec:::.tpl_registry), add = TRUE)
  suppressMessages(tfl_template(nm, kind = "table", layout = "summary",
    params = list(tfl_param("population", "SAF", doc = "the analysis set's id")),
    body = function(a, ctx) NULL))
  tflspec:::.sheets_of_study(d)
  expect_identical(.memo_runs(), n + 1L)
  tflspec:::.sheets_of_study(d)
  expect_identical(.memo_runs(), n + 1L)
})
