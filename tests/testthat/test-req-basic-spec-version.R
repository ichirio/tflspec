# Basic normal-path test of requirement SR0011 for a report
# SPEC file: it takes `spec_version:`.  Fictional data only.

test_that("SR0011 a report SPEC file takes spec_version: as an integer", {
  d <- withr::local_tempdir()
  f <- file.path(d, "T-14-1-1.yml")
  body <- c("id: T-14-1-1", "kind: table", "label: Demographic characteristics",
            "template: {name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]}")
  writeLines(c(sprintf("spec_version: %d", tflspec:::.spec_version), body), f)
  out <- tfl_read_output(f)
  expect_s3_class(out, "tfl_output")
  expect_identical(out$id, "T-14-1-1")
  # (the same report as with none: the version is the file's, not the report's)
  writeLines(body, f)
  expect_identical(out, tfl_read_output(f))
})
