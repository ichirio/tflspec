# A figure, or a template whose analysis is a series function, on a subset
# with no record stops with a message that names the report and its empty
# data (tflspec#1430), as the ARD step's (#678) does.  Sample data only.

esm_study <- function(d) {
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adtte")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)),
                     file.path(d, "adam", paste0(x, ".xpt")))
  }
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "DMY-001"))
  copy_series_templates(d, series = "tflspec_v1")
  dir.create(file.path(d, "spec", "outputs"), showWarnings = FALSE)
  d
}

esm_run <- function(d, id, tpl) {
  writeLines(c(paste0("id: ", id), paste0("label: ", id), tpl,
               '  where: !r USUBJID == "NO-SUCH-ID"'),
             file.path(d, "spec", "outputs", paste0(id, ".yml")))
  tryCatch(suppressWarnings(suppressMessages(tfl_run_output(id, dir = d))),
           error = function(e) e)
}

test_that("f_km and sample_dm_fn on a subset with no record stop naming the report and its empty data", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("survival")
  d <- esm_study(file.path(tempfile("esm-"), "study"))
  on.exit(unlink(dirname(d), recursive = TRUE))
  km <- esm_run(d, "F-KM", c("kind: figure", "template:", "  name: tflspec_v1/f_km",
                             "  population: ITT", "  param: OS", "  by: TRT01A"))
  expect_s3_class(km, "error")
  msg <- conditionMessage(km)
  expect_match(msg, "The report F-KM reads no records: its data adtte_sub is empty", fixed = TRUE)
  expect_match(msg, "dataset ADTTE", fixed = TRUE)
  expect_match(msg, 'USUBJID == "NO-SUCH-ID"', fixed = TRUE)
  dm <- esm_run(d, "T-DM", c("kind: table", "template:", "  name: tflspec_v1/sample_dm_fn",
                             "  by: [TRT01A]"))
  expect_s3_class(dm, "error")
  expect_match(conditionMessage(dm), "The report T-DM reads no records: its data adsl_sub is empty",
               fixed = TRUE)
})
