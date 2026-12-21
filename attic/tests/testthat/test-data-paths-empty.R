# Moved out of tests/testthat/test-data-paths-empty.R (attic).

# (SR1272: since #1294 a where that selects no record builds the ARD of
# none -- the header N, and the subjects with a record 0 -- in place of
# #678's stop; the stop's message is the next test's, an analysis that
# still stops)
test_that("SR1272: a template whose where selects no record builds its ARD of none", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("dplyr")
  d <- withr_tempdir()
  ed_study(d)
  for (w in c('PARAMCD %in% c("ALT", "HGB") & ONTRTFL == "Y" & is.na(ABLFL) & ABLFL == "Y"',
              'PARAMCD == "NOSUCH"')) {
    e <- ed_shift(d, w)
    expect_false(inherits(e, "error"), info = w)
    n <- e$stat[e$analysis_id %in% "ANY_RECORD" & e$stat_name %in% "n"]
    expect_gt(length(n), 0L)
    expect_true(all(unlist(n) == 0), info = w)
  }
  # is.na() selects the baseline-free records: its subjects are counted
  ok <- ed_shift(d, 'PARAMCD %in% c("ALT", "HGB") & ONTRTFL == "Y" & is.na(ABLFL)')
  expect_false(inherits(ok, "error"))
  expect_gt(sum(unlist(ok$stat[ok$analysis_id %in% "ANY_RECORD" & ok$stat_name %in% "n"])), 0)
})

test_that("an error with data that has records is the error as it was; a failing check falls back", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- withr_tempdir()
  ed_study(d)
  st <- tfl_read_study_spec(d)
  # a program that stops on something else: nothing to say about records
  env <- new.env()
  e <- tryCatch(tflspec:::.eval_study_code("x <- data.frame(a = 1)\nstop('plain failure')", env, st, d),
                error = function(e) e)
  expect_false(inherits(e, "tflspec_empty_data"))
  expect_identical(conditionMessage(e), "plain failure")
  # data with no records, but the study cannot be read for the message
  env2 <- new.env()
  e2 <- tryCatch(tflspec:::.eval_study_code("adsl <- data.frame(a = 1)[0, , drop = FALSE]\nstop('other failure')",
                                            env2, list(not = "a study"), d),
                 error = function(e) e)
  expect_false(inherits(e2, "tflspec_empty_data"))
  expect_identical(conditionMessage(e2), "other failure")
  # a build that works never looks: no message function called
  called <- FALSE
  testthat::local_mocked_bindings(.empty_data_message = function(...) { called <<- TRUE; NULL })
  ok <- ed_shift(d, 'PARAMCD == "ALT" & ONTRTFL == "Y"')
  expect_false(inherits(ok, "error"))
  expect_false(called)
})
