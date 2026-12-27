# A report whose data has no records says so (#678): the build that stops
# on it names the report, the dataset, the analysis set and the `where`, and
# keeps the error it stopped with.  Looked for on the failure path only.

ed_study <- function(d) {
  data <- tplfig_study(d, c("adsl", "adlb", "adae"), "EMPTY-1")
  # a transport file holds "" for no value (not NA): counted from the file
  expect_gt(sum(data$adlb$ABLFL == ""), 0L)
  expect_identical(sum(is.na(data$adlb$ABLFL)), 0L)
  data
}

ed_shift <- function(d, where) {
  f <- file.path(d, "spec", "outputs", "T-ED.yml")
  tfl_write_output(tfl_set_report_set(tfl_output("T-ED", "table",
                              template = list(name = "shift",
                                              population = "SAF", where = where)), "SAF"), f)
  st <- tfl_read_study_spec(d)
  tryCatch(suppressMessages(tfl_build_ard(st, output_id = "T-ED", dir = d, save = FALSE)),
           error = function(e) e)
}

test_that("an analysis of an analysis: analyses report on no records: named too", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("dplyr")
  d <- withr_tempdir()
  ed_study(d)
  o <- spec_output("table", "T-AN", ard = list(analyses = list(
    list(id = "LB", method = "cards::ard_tabulate", dataset = "ADLB",
         population = "SAF", by = "TRT01A", variables = "ANRIND",
         where = 'PARAMCD == "NOSUCH"'))))
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-AN.yml"))
  st <- tfl_read_study_spec(d)
  e <- tryCatch(suppressMessages(tfl_build_ard(st, output_id = "T-AN", dir = d, save = FALSE)),
                error = function(e) e)
  skip_if_not(inherits(e, "error"), "cards builds an ARD from no records here")
  expect_s3_class(e, "tflspec_empty_data")
  msg <- conditionMessage(e)
  expect_match(msg, "report T-AN", fixed = TRUE)
  expect_match(msg, "dataset ADLB", fixed = TRUE)
  expect_match(msg, "analysis set SAF", fixed = TRUE)
  expect_match(msg, 'where PARAMCD == "NOSUCH"', fixed = TRUE)
  expect_match(msg, "The build stopped with:", fixed = TRUE)
})
