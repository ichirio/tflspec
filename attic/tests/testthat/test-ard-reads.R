# Moved out of tests/testthat/test-ard-reads.R (attic).

test_that("a template figure whose analyses come only from the template is one own row", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  tplfig_study(d, c("adsl", "adtte"), "RD-1")
  o <- tfl_set_report_set(tfl_output("F-9-1", "figure", label = "Forest",
                  template = list(name = "forest_hr",
                                  param = "PFS", population = "SAF", group = "TRT01A",
                                              subgroups = c("SEX", "AGEGR1"))), "SAF")
  copy_series_templates(d, series = "tflspec_v1")
  r <- tfl_ard_reads(tfl_read_study_spec(d), list(`F-9-1` = o))
  expect_identical(nrow(r), 1L)
  expect_identical(r$reads, "F-9-1")
  expect_identical(r$kind, "own")
  expect_true(is.na(r$reason))
  reads_invariant(r)
})
