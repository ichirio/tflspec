# Basic normal-path tests of the SPEC's form version 3 (spec SR0012,
# SR0014, SR0011) and the report's `analysis:` list (SR0120).  Fictional
# data only.

v3_report <- c("id: T-14-1-1", "kind: table", "label: Demographic characteristics",
               "template: {name: tflspec_v1/standard_table}")

test_that("SR0012 a report file is written with spec_version: 3 at its top", {
  d <- withr::local_tempdir()
  f <- file.path(d, "T-14-1-1.yml")
  writeLines(v3_report, f)
  out <- tfl_read_output(f)
  g <- file.path(d, "again.yml")
  tfl_write_output(out, g)
  expect_identical(readLines(g)[1L], "spec_version: 3")
  expect_identical(tfl_read_output(g), out)
})

test_that("SR0014 a file of spec_version 2 stops, saying the version to write", {
  d <- withr::local_tempdir()
  f <- file.path(d, "T-14-1-1.yml")
  writeLines(c("spec_version: 2", v3_report), f)
  expect_error(tfl_read_output(f), "spec_version: 3", fixed = TRUE)
  writeLines(c("spec_version: 2", "study_id: V-1"), file.path(d, "study.yml"))
  expect_error(tfl_read_study_spec(d), class = "tflspec_old_form")
})

test_that("SR0120 a report's analysis: is written as the list of its analyses", {
  d <- withr::local_tempdir()
  f <- file.path(d, "T-14-1-1.yml")
  writeLines(c(v3_report, "data: [{id: adsl_sub, from: ADSL}]",
               "analysis:", "  - {id: AGE, method: continuous, data: adsl_sub, variables: [AGE]}"), f)
  g <- file.path(d, "again.yml")
  tfl_write_output(tfl_read_output(f), g)
  y <- yaml::read_yaml(g)
  expect_null(names(y$analysis))
  expect_identical(y$analysis[[1L]]$id, "AGE")
})

test_that("SR0120 a template file's analysis: written as the map stops too", {
  d <- withr::local_tempdir()
  copy_series_templates(d, series = "tflspec_v1")
  f <- list.files(d, "^tflspec_summary[.]yml$", recursive = TRUE, full.names = TRUE)[1L]
  x <- readLines(f)
  at <- grep("^analysis:", x)
  nxt <- at + which(!grepl("^( |$)", x[(at + 1L):length(x)]))[1L]
  writeLines(c(x[seq_len(at)], "  analyses:", paste0("  ", x[(at + 1L):(nxt - 1L)]), x[nxt:length(x)]), f)
  rep <- list(id = "T-1", kind = "table", label = "Demographics",
              template = list(name = "tflspec_v1/tflspec_summary", population = "SAF",
                              by = "TRT01A", categorical = list("SEX")))
  expect_error(tfl_template_resolve(rep, study = structure(list(settings = list()), study_dir = d)),
               class = "tflspec_old_form")
})
