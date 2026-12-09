# One basic normal-path test for each of a few requirements (functional spec).

report_lines <- function(..., id = "T-1") {
  c(paste0("id: ", id), "kind: table", "template: {name: tflspec_v1/standard_table}", ...)
}

read_report <- function(lines, env = parent.frame()) {
  f <- withr::local_tempfile(fileext = ".yml", .local_envir = env)
  writeLines(lines, f)
  tfl_read_output(f)
}

test_that("1-3-1 the part SPEC files take spec_version as an integer", {
  b <- tfl_builtin_standards()
  f <- withr::local_tempfile(fileext = ".yml")
  v <- tflspec:::.spec_version
  expect_true(is.integer(v))
  tfl_write_ard_methods(tflspec:::.ard_methods_builtin(), f)
  expect_identical(readLines(f)[1L], paste0("spec_version: ", v))
  expect_s3_class(tfl_read_ard_methods(f), "data.frame")
  tfl_write_ard_statistics(tflspec:::.ard_statistics_builtin(), f)
  expect_s3_class(tfl_read_ard_statistics(f), "data.frame")
  tfl_write_code_templates(b$code_templates, f)
  expect_s3_class(tfl_read_code_templates(f), "data.frame")
  tfl_write_setup_code(b$setup_code, f)
  expect_s3_class(tfl_read_setup_code(f), "data.frame")
})

test_that("2-1-11 setup is not written in a report SPEC", {
  expect_s3_class(read_report(report_lines()), "tfl_output")
  expect_error(read_report(report_lines("setup: {x: 1}")), "`setup`: not a key")
})

test_that("3-1-5-1 a report SPEC needs id and kind", {
  o <- read_report(report_lines(id = "T-9"))
  expect_identical(c(o$id, o$kind), c("T-9", "table"))
  expect_error(read_report(report_lines()[-1L]), "lacks id")
  expect_error(read_report(report_lines()[-2L]), "lacks kind")
})

test_that("3-1-5-6 a top-level figure_style in a report SPEC is an error", {
  expect_error(read_report(report_lines("figure_style: {a: 1}")), "`figure_style`: not a key")
})

test_that("3-1-6 a report SPEC's codelists is written once, at the top level", {
  o <- read_report(report_lines("codelists:", "  SEX: [{value: F, label: Female}]"))
  expect_identical(o$codelists$SEX[[1L]]$label, "Female")
  expect_error(read_report(report_lines("common:", "  codelists: {SEX: [F]}")),
               "`common: codelists`: not a key")
})
