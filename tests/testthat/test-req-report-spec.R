# Requirement tests of the report SPEC (spec chapter 5): what a report
# SPEC file may say of its template and of its analyses.  The study is
# written here, on the test-only series tflspec_chain
# (fixtures/series/tflspec_chain) or on the fictional sample data.

rs_chain_study <- function(env = parent.frame()) {
  d <- withr::local_tempdir("reqrep", .local_envir = env)
  write_study_yml(d, "study_id: RS-1")
  copy_series_templates(d, series = "tflspec_chain", dir = normalizePath(test_path("fixtures", "series")))
  dir.create(file.path(d, "spec", "outputs"))
  d
}

rs_report <- function(d, id, lines) {
  f <- file.path(d, "spec", "outputs", paste0(id, ".yml"))
  writeLines(c(paste0("id: ", id), "kind: table", "label: A table", lines), f)
  f
}

test_that("SR0202 a report SPEC cannot change its template's argument definitions or defaults", {
  d <- rs_chain_study()
  s <- tfl_read_study_spec(d)
  # (the arguments' values: taken)
  f <- rs_report(d, "T-1", c("template:", "  name: tflspec_chain/base", "  by: TRT01A", "  total: true"))
  r <- tfl_resolve_output(tfl_read_output(f), s)
  expect_s3_class(r, "tfl_output")
  # a definition under template: is no argument of the template
  f <- rs_report(d, "T-1", c("template:", "  name: tflspec_chain/base", "  by: TRT01A",
                             "  params: {total: {default: true}}"))
  expect_error(tfl_resolve_output(tfl_read_output(f), s), "has no argument params")
  # a definition at the top is no key of a report
  f <- rs_report(d, "T-1", c("template: {name: tflspec_chain/base, by: TRT01A}",
                             "params: {total: {type: logical, default: true}}"))
  expect_error(tfl_read_output(f), "`params`: not a key", class = "tflspec_spec_keys")
})

test_that("SR0203 a report SPEC file with no template: stops when it is read", {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("id: T-NT", "kind: table", "label: A table", "content:",
               "  - table_plan: {cols: TRT01A}"), f)
  e <- tryCatch(tfl_read_output(f), error = function(e) e)
  expect_s3_class(e, "tflspec_no_template")
  expect_match(conditionMessage(e), "report T-NT names no template", fixed = TRUE)
  # (the message says what to write: the kind's style)
  expect_match(conditionMessage(e), "standard_table", fixed = TRUE)
})

test_that("SR0874 a report SPEC names its analyses' method and statistics by the part SPEC's names", {
  skip_on_cran()
  skip_if_not_installed("haven")
  root <- withr::local_tempdir("reqrep874")
  d <- as_study(root)
  unlink(list.files(file.path(d, "spec", "outputs"), full.names = TRUE))
  writeLines(c("id: X-1", "kind: table", "label: Age",
               "template: {name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]}",
               "data:", "  - {id: adsl_sub, from: ADSL, population: SAF}",
               "analysis:",
               "  - {id: AGE, method: my_summary, data: adsl_sub, by: [TRT01A], variables: [AGE],",
               "     statistics: [N, mean]}",
               "content:", "  - table_plan: {cols: TRT01A, rows: {group: variable}}"),
             file.path(d, "spec", "outputs", "X-1.yml"))
  # the study's ARD methods: a part SPEC whose method `my_summary` calls cards::ard_summary
  fm <- file.path(root, "ard_methods.yml")
  writeLines(c(sprintf("spec_version: %d", tflspec:::.spec_version), "methods:",
               "  - {method: my_summary, call: 'cards::ard_summary', kind: continuous}"), fm)
  st <- tfl_read_study_spec(d)
  body <- function(methods) {
    # (the report's rows are read before `methods =` is taken, and say the
    # name is no keyword of the built-in methods: a warning, not this test's)
    suppressWarnings(suppressMessages(tfl_ard_code(st, output_id = "X-1", save = FALSE,
                                                   part = "body", methods = methods)))
  }
  code <- body(fm)
  expect_true(any(grepl("ard_summary(", code, fixed = TRUE)))
  expect_false(any(grepl("my_summary(", code, fixed = TRUE)))
  expect_true(any(grepl("continuous_summary_fns(c(\"N\", \"mean\"))", code, fixed = TRUE)))
  # a part SPEC without the name: the method is read as the study's own function
  code <- body(tflspec:::.ard_methods_builtin())
  expect_true(any(grepl("my_summary(", code, fixed = TRUE)))
})
