# A page text (a title, a footnote, a header or footer line) written with `\n`
# (a backslash and an n, as a YAML plain value has it) is a line break in the
# finished RTF, in the preview as in the written program.  Fictional data only.

test_that("a written \\n in a title, footnote, header and footer is a line break in the preview", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("rtfreporter")
  d <- withr::local_tempdir()
  dir.create(file.path(d, "adam"))
  adsl <- data.frame(STUDYID = "FIC-1", USUBJID = paste0("S", 1:6),
                     TRT01A = rep(c("Arm A", "Arm B"), each = 3L), SAFFL = "Y",
                     AGE = c(30, 41, 52, 35, 47, 60), stringsAsFactors = FALSE)
  haven::write_xpt(adsl, file.path(d, "adam", "adsl.xpt"))
  invisible(utils::capture.output(.test_study_init(d, adam = "adam", study_id = "FIC-1")))
  copy_series_templates(d, series = "tflspec_v1")
  f <- file.path(d, "spec", "outputs", "T-1.yml")
  writeLines(c("id: T-1", "kind: table", "label: Summary",
               "codelists:", "  TRT01A:", "    - value: Arm A", "    - value: Arm B",
               "template:", "  name: tflspec_v1/t_summary", "  population: SAF",
               "  by: [TRT01A]", "  continuous: [AGE]",
               "page:",
               "  titles:", "    '1': {center: 'Title A\\nTitle B'}",
               "  footnotes:", "    '1': {left: 'Note A\\nNote B'}",
               "  header:", "    '1': {left: 'Head A\\nHead B'}",
               "  footer:", "    '1': {right: 'Foot A\\nFoot B'}"), f)
  st <- tfl_read_study_spec(d)
  tfl_write_output(tfl_template_to_spec(tfl_read_output(f), st), f)
  rtf <- paste(readLines(tfl_run_output("T-1", dir = d), warn = FALSE), collapse = "\n")
  for (w in c("Title", "Note", "Head", "Foot")) {
    expect_true(grepl(paste0(w, " A\\line ", w, " B"), rtf, fixed = TRUE), info = w)
    expect_false(grepl(paste0(w, " A\\\\n"), rtf, fixed = TRUE), info = w)
  }
  # (the code the report is written from says the same: a line break, not two characters)
  st <- tfl_read_study_spec(d)
  o <- tfl_resolve_output(tfl_read_output(f), st)
  code <- paste(tfl_report_code(o, study = st), collapse = "\n")
  expect_match(code, "Title A\\nTitle B", fixed = TRUE)
  expect_false(grepl("Title A\\\\nTitle B", code, fixed = TRUE))
})

test_that("a real line break in a title (double quotes) is both lines in the RTF, and the report's program parses with a # a line", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("rtfreporter")
  d <- withr::local_tempdir()
  dir.create(file.path(d, "adam"))
  adsl <- data.frame(STUDYID = "FIC-1", USUBJID = paste0("S", 1:6),
                     TRT01A = rep(c("Arm A", "Arm B"), each = 3L), SAFFL = "Y",
                     AGE = c(30, 41, 52, 35, 47, 60), stringsAsFactors = FALSE)
  haven::write_xpt(adsl, file.path(d, "adam", "adsl.xpt"))
  invisible(utils::capture.output(.test_study_init(d, adam = "adam", study_id = "FIC-1")))
  copy_series_templates(d, series = "tflspec_v1")
  f <- file.path(d, "spec", "outputs", "T-1.yml")
  writeLines(c("id: T-1", "kind: table", "label: \"Summary\\nsecond line of the label\"",
               "codelists:", "  TRT01A:", "    - value: Arm A", "    - value: Arm B",
               "template:", "  name: tflspec_v1/t_summary", "  population: SAF",
               "  by: [TRT01A]", "  continuous: [AGE]",
               "page:",
               "  titles:", "    '1': {center: \"Demographics\\nSafety set\"}"), f)
  st <- tfl_read_study_spec(d)
  tfl_write_output(tfl_template_to_spec(tfl_read_output(f), st), f)
  rtf <- paste(readLines(tfl_run_output("T-1", dir = d), warn = FALSE), collapse = "\n")
  expect_true(grepl("Demographics\\line Safety set", rtf, fixed = TRUE))
  st <- tfl_read_study_spec(d)
  o <- tfl_resolve_output(tfl_read_output(f), st)
  code <- tfl_report_code(o, study = st)
  expect_no_error(parse(text = code, keep.source = FALSE))
})
