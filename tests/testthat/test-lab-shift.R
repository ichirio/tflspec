# The shift of the laboratory reference range category (t_lab_shift, spec
# 3-34-3-8, 3-34-5): the tests and the records are the report's; a subject with
# two or more records for a test stops the table.

test_that("SR1468: one_record_each(): the data as it is with one record a subject and test; else an error with the count, the first subject and test, and what to write", {
  e <- new.env()
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = e)
  f <- e$one_record_each
  d <- data.frame(USUBJID = c("S1", "S1", "S2", "S2"), PARAMCD = c("ALT", "HGB", "ALT", "ALT"), ANRIND = "NORMAL")
  expect_identical(f(d[1:3, ]), d[1:3, ])
  expect_error(f(d), "1 subject has more than one record for a test \\(1 subject and test pairs\\).*subject S2, test ALT.*narrow `where`")
})

lsl_run <- function(d, where) {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("rtfreporter")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adlb")) {
    haven::write_xpt(tflspec:::.ai_chr(get(x, asNamespace("tflspec"))), file.path(d, "adam", paste0(x, ".xpt")))
  }
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "T3-2"))
  copy_series_templates(d, series = "tflspec_v1")
  dir.create(file.path(d, "spec", "outputs"), showWarnings = FALSE)
  writeLines(c("id: S-1", "kind: table", "label: A report", "template:", "  name: tflspec_v1/t_lab_shift",
               "  param: [ALT]", where),
             file.path(d, "spec", "outputs", "S-1.yml"))
  suppressWarnings(suppressMessages(tfl_run_output("S-1", dir = d)))
}

test_that("SR1459: t_lab_shift with a where that leaves one record: Normal and High (the categories ALT has) after baseline, a page a test", {
  d <- withr::local_tempdir()
  rtf <- lsl_run(d, "  where: AVISIT == \"WORST POST-BASELINE\"")
  txt <- paste(readLines(rtf, warn = FALSE), collapse = "\n")
  for (w in c("NORMAL", "HIGH", "Baseline")) expect_match(txt, w, fixed = TRUE)
})

test_that("SR1468: t_lab_shift with two or more records for a subject and test stops and says to narrow where", {
  d <- withr::local_tempdir()
  expect_error(lsl_run(d, "  where: ~"), "more than one record for a test.*narrow `where`")
})
