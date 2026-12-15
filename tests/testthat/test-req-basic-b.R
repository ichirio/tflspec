# One basic normal-path test for each of a few requirements (functional spec).

report_lines <- function(..., id = "T-1") {
  c(paste0("id: ", id), "kind: table", "template: {name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]}", ...)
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
  tfl_write_ard_methods(tflspec:::.series_part("methods"), f)
  expect_identical(readLines(f)[1L], paste0("spec_version: ", v))
  expect_s3_class(tfl_read_ard_methods(f), "data.frame")
  tfl_write_ard_statistics(tflspec:::.series_part("statistics"), f)
  expect_s3_class(tfl_read_ard_statistics(f), "data.frame")
  tfl_write_code_templates(b$code_templates, f)
  expect_s3_class(tfl_read_code_templates(f), "data.frame")
  tfl_write_setup_code(b$setup_code, f)
  expect_s3_class(tfl_read_setup_code(f), "data.frame")
})

test_that("SR0187 a report SPEC needs id and kind", {
  o <- read_report(report_lines(id = "T-9"))
  expect_identical(c(o$id, o$kind), c("T-9", "table"))
  expect_error(read_report(report_lines()[-1L]), "lacks id")
  expect_error(read_report(report_lines()[-2L]), "lacks kind")
})

test_that("SR0192 a top-level figure_style in a report SPEC is an error", {
  expect_error(read_report(report_lines("figure_style: {a: 1}")), "`figure_style`: not a key")
})

test_that("SR0193 a report SPEC's codelists is written once, at the top level", {
  o <- read_report(report_lines("codelists:", "  SEX: [{value: F, label: Female}]"))
  expect_identical(o$codelists$SEX[[1L]]$label, "Female")
  # (`common:` itself is an old form now: it stops, whatever it holds -- spec 9-3)
  expect_error(read_report(report_lines("common:", "  codelists: {SEX: [F]}")),
               class = "tflspec_spec_form")
})
