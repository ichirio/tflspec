# SR1535: a report's file written over keeps the form of its conditions, whoever
# writes it (tfl_write_output(), the widths): a map that says the same R is the
# map, an old `!r` stays `!r`, a changed condition is what the report says now.
# Fictional data only: the package's sample ADSL and ADAE.

wk_lines <- function(d, id = "T-1") {
  readLines(file.path(d, "spec", "outputs", paste0(id, ".yml")), encoding = "UTF-8", warn = FALSE)
}

wk_report <- function(d, id = "T-1") {
  writeLines(c("spec_version: 3", paste("id:", id), "kind: table", "label: Events", "template:",
               "  name: tflspec_v1/t_event", "  population: SAF", "  from: ADAE", "  subject_from: ADSL",
               "  by: TRT01A", "  where: {AESEV: [MILD, MODERATE]}",
               "  events:", "    - {id: ANY, label: Any, where: {AESER: Y, TRTEMFL: Y}}",
               "    - {id: SER, label: Serious, where: !r 'AESER == \"Y\"'}"),
             file.path(d, "spec", "outputs", paste0(id, ".yml")))
  invisible(d)
}

test_that("SR1535 tfl_write_output() writes a map, an !r and a list of values; a changed condition is written as it now is", {
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f), add = TRUE)
  writeLines(c("spec_version: 3", "id: T-1", "kind: table", "label: X", "template:",
               "  name: tflspec_v1/t_event", "  population: SAF", "  from: ADAE", "  subject_from: ADSL",
               "  by: TRT01A", "  where: {AESEV: [MILD, MODERATE]}", "  events:",
               "    - {id: ANY, label: Any, where: {AESER: Y, TRTEMFL: Y}}",
               "    - {id: SER, label: Serious, where: !r 'AESER == \"Y\"'}"), f)
  o <- tfl_read_output(f)
  tfl_write_output(o, f)
  x <- paste(readLines(f, encoding = "UTF-8"), collapse = "\n")
  expect_match(x, "AESEV: \\[MILD, MODERATE\\]|AESEV:\\s*\\n\\s*- '?MILD")
  expect_match(x, "AESER: '?Y'?")
  expect_match(x, "TRTEMFL: '?Y'?")
  expect_match(x, "where: !r AESER == \"Y\"", fixed = FALSE)
  expect_false(grepl("%in%", x, fixed = TRUE))
  # one condition changed: its new R (here it is no longer a map's R), the others stand
  o$template$where <- tfl_r("AGE >= 18")
  tfl_write_output(o, f)
  x <- paste(readLines(f, encoding = "UTF-8"), collapse = "\n")
  expect_match(x, "where: !r AGE >= 18", fixed = TRUE)
  expect_match(x, "AESER: '?Y'?")
  # a file that is not there: written as it is
  g <- tempfile(fileext = ".yml")
  on.exit(unlink(g), add = TRUE)
  tfl_write_output(o, g)
  expect_true(file.exists(g))
})

test_that("SR1535 tfl_fill_widths() writes the report's file with its conditions in their form", {
  skip_if_not_installed("rtfreporter")
  d <- withr::local_tempdir()
  dir.create(file.path(d, "adam"))
  saveRDS(tflspec::adsl, file.path(d, "adam", "adsl.rds"))
  invisible(.test_study_init(d, adam = "adam", study_id = "ONCO-01", overwrite = TRUE))
  copy_init_series(d)
  f <- file.path(d, "spec", "outputs", "T-1.yml")
  o <- spec_output("table", "T-1")
  o$ard <- list(analysis_data = list(list(id = "adsl_a", from = "ADSL", where = tfl_r("SAFFL == \"Y\"")),
                                     list(id = "adsl_b", from = "ADSL", where = tfl_r("SEX %in% c(\"F\", \"M\")")),
                                     list(id = "adsl_c", from = "ADSL", where = tfl_r("AGE > 18"))),
                analyses = list(list(id = "AGE", method = "continuous", dataset = "ADSL",
                                     population = "SAF", by = list("TRT01A"), variables = list("AGE"))))
  o$data <- list(source = "ard")
  o$content <- list(tfl_item("table_plan", list(cols = "TRT01A", rows = list(group = "variable"))),
                    tfl_item("plan_cells", list(continuous = list(n = "{N:.0f}", "Mean (SD)" = "{mean:.1f} ({sd:.2f})"))))
  tfl_write_output(o, f)
  # the file as a person wrote it: two maps (one of two values) and an !r
  l <- readLines(f, encoding = "UTF-8")
  l <- sub("where: !r SAFFL == \"Y\"", "where: {SAFFL: 'Y'}", l, fixed = TRUE)
  l <- sub("where: !r SEX %in% c(\"F\", \"M\")", "where: {SEX: ['F', 'M']}", l, fixed = TRUE)
  writeLines(l, f)
  expect_true(any(grepl("SAFFL: 'Y'", l, fixed = TRUE)))
  set <- suppressMessages(tfl_fill_widths(d, output_id = "T-1", assumption = FALSE))
  expect_identical(set, "T-1")
  x <- paste(readLines(f, encoding = "UTF-8"), collapse = "\n")
  expect_match(x, "widths")
  expect_match(x, "SAFFL: '?Y'?")
  expect_match(x, "SEX: \\[F, M\\]|SEX:\\s*\\n\\s*- '?F")
  expect_match(x, "where: !r AGE > 18", fixed = TRUE)
  expect_false(grepl("%in%", x, fixed = TRUE))
})

test_that("SR1535 tfl_write_study_part() writes data.yml with a population's map and an !r, a changed one is its new R", {
  d <- withr::local_tempdir()
  dir.create(file.path(d, "spec"), recursive = TRUE)
  f <- file.path(d, "spec", "data.yml")
  writeLines(c("populations:", "  - id: SAF", "    dataset: ADSL", "    where: {SAFFL: Y}",
               "  - id: ITT", "    dataset: ADSL", "    where: !r ITTFL == \"Y\"",
               "  - id: TWO", "    dataset: ADSL", "    where: {SAFFL: [Y, N]}"), f)
  s <- tfl_read_study_spec(d)
  tfl_write_study_part(s, "data", f)
  x <- paste(readLines(f, encoding = "UTF-8"), collapse = "\n")
  expect_match(x, "SAFFL: '?Y'?")
  expect_match(x, "where: !r ITTFL == \"Y\"", fixed = TRUE)
  expect_match(x, "SAFFL:\\s*\\n\\s*- '?Y'?\\s*\\n\\s*- '?N'?|SAFFL: \\[Y, N\\]")
  expect_false(grepl("%in%", x, fixed = TRUE))
})

test_that("SR1535 a report read and written to a new file (a copy, a renamed report) keeps a data row's map and an !r", {
  f <- tempfile(fileext = ".yml")
  g <- tempfile(fileext = ".yml")
  on.exit(unlink(c(f, g)), add = TRUE)
  writeLines(c("spec_version: 3", "id: T-1", "kind: table", "label: X", "template:",
               "  name: tflspec_v1/t_event", "  population: SAF", "  from: ADAE", "  subject_from: ADSL", "  by: TRT01A",
               "data:", "  - id: adae_sub", "    where: {AESER: Y}",
               "  - id: adsl_sub", "    where: [{SAFFL: Y}, !r 'AGE > 18']",
               "  - id: other", "    where: !r AESEV == \"MILD\"",
               "content:", "  - plan_filter:", "      where: {AESEV: MILD}"), f)
  o <- tfl_read_output(f)
  tfl_write_output(o, g)
  x <- paste(readLines(g, encoding = "UTF-8"), collapse = "\n")
  expect_match(x, "where: \\{AESER: '?Y'?\\}|AESER: '?Y'?")
  expect_match(x, "SAFFL: '?Y'?")
  expect_match(x, "where: !r AGE > 18|!r AGE > 18", fixed = FALSE)
  expect_match(x, "where: !r AESEV == \"MILD\"", fixed = TRUE)
  expect_match(x, "AESEV: '?MILD'?")
  expect_false(grepl("AESER == ", x, fixed = TRUE))
  # copied from the copy: the same
  h <- tempfile(fileext = ".yml")
  on.exit(unlink(h), add = TRUE)
  tfl_write_output(tfl_read_output(g), h)
  expect_identical(readLines(h), readLines(g))
  # one data row's condition changed: its R, the others stand
  o$ard$analysis_data[[1L]]$where <- tfl_r('AESER == "N"')
  tfl_write_output(o, h)
  y <- paste(readLines(h, encoding = "UTF-8"), collapse = "\n")
  expect_match(y, "where: !r AESER == \"N\"", fixed = TRUE)
  expect_match(y, "SAFFL: '?Y'?")
})
