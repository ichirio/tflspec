# Moved out of tests/testthat/test-cov-1124-report-programs.R (attic).

test_that("a table template's records are the resolved template's", {
  x <- rpc_inputs("sample")
  o <- tfl_output("L-T", "listing", template = list(name = "listing", columns = list(list(vars = "USUBJID", label = "Subject")), data = "ADAE"))
  code <- .rp_table_objects_code(o, x$study)
  expect_true(length(code) > 0L)
  expect_true(any(grepl("adae", unlist(code), fixed = TRUE)))
})
