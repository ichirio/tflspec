# Basic normal-path tests of chapter 10 requirements, 10-1 and 10-2 (functional
# spec, tfl_dev spec/tflspec/10-excel.md), named by their IDs.  One check of
# each requirement only; the edges and errors come after the spec settles.
# Fictional data only.

# a copy of the sample spec folder (its series copied in it)
rbe_sample <- function(env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  file.copy(list.files(system.file("extdata", "spec-yaml", package = "tflspec"), full.names = TRUE),
            d, recursive = TRUE)
  d
}

# the workbook's sheet `sheet` edited by `fun` (a data frame of text cells)
rbe_edit <- function(f, sheet, fun) {
  wb <- openxlsx::loadWorkbook(f)
  x <- openxlsx::read.xlsx(wb, sheet)
  x[] <- lapply(x, as.character)
  x <- fun(x)
  openxlsx::removeWorksheet(wb, sheet)
  openxlsx::addWorksheet(wb, sheet)
  openxlsx::writeData(wb, sheet, x, keepNA = FALSE)
  openxlsx::saveWorkbook(wb, f, overwrite = TRUE)
}

# a small study folder: one report that refers to the study's list SEX
rbe_study <- function(env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(d, "spec", "outputs"), recursive = TRUE)
  writeLines(c(paste0("spec_version: ", tflspec:::.spec_version), "study_id: RB-1", "title: basic",
               "settings:", "  output_path: output/tfl",
               "  program_dir: programs/tfl", "keys:", "  id: USUBJID"),
             file.path(d, "study.yml"))
  writeLines(c("datasets:", "  - dataset: ADSL", "    level: ADaM", "    path: adam/adsl.xpt",
               "populations:", "  - id: SAF", "    dataset: ADSL", "    where: !r SAFFL == \"Y\"",
               "    label: Safety Population"),
             file.path(d, "spec", "data.yml"))
  writeLines(c("codelists:", "  SEX: [{value: F, label: Female}, {value: M, label: Male}]"),
             file.path(d, "spec", "defaults.yml"))
  copy_series_templates(d, series = "tflspec_v1")
  writeLines(c("id: T-1", "kind: table", "label: One", "common: {population: SAF}",
               "template: {name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]}",
               "codelists:", "  SEX: {list: SEX}",
               "content:", "  - table_plan: {cols: TRT01A, rows: {group: variable}}"),
             file.path(d, "spec", "outputs", "T-1.yml"))
  d
}

# sheets to a fresh study folder with the series copied
rbe_to_yaml <- function(sh, env = parent.frame(), ...) {
  to <- withr::local_tempdir(.local_envir = env)
  copy_series_templates(to, series = "tflspec_v1")
  suppressMessages(tfl_yaml_from_sheets(sh, to, ...))
  to
}

test_that("SR0604 tfl_write_spec_xlsx() writes the spec to a workbook, and lists what it leaves out", {
  skip_if_not_installed("openxlsx")
  d <- rbe_sample()
  f <- withr::local_tempfile(fileext = ".xlsx")
  r <- tfl_write_spec_xlsx(d, f)
  expect_true(file.exists(f))
  expect_true(all(c("analyses", "titles", "tokens") %in% readxl::excel_sheets(f)))
  expect_identical(sort(r$sheets), sort(readxl::excel_sheets(f)))
  expect_s3_class(r$not_in_xlsx, "data.frame")
})

test_that("SR0605 tfl_write_spec_xlsx() writes the YAML as flat rows, a list in one cell", {
  skip_if_not_installed("openxlsx")
  d <- rbe_sample()
  f <- withr::local_tempfile(fileext = ".xlsx")
  tfl_write_spec_xlsx(d, f)
  an <- as.data.frame(readxl::read_excel(f, "analyses", col_types = "text"))
  expect_identical(an$output_id, rep("T-14-1-1", 3L))
  expect_identical(an$id, c("BIGN", "CONT", "CAT"))
  expect_identical(an$variables[3L], "AGEGR1 | SEX | RACE | ECOGBL")
})

test_that("SR0606 tfl_import_spec_xlsx() reads the workbook and reports what it changes", {
  skip_if_not_installed("openxlsx")
  d <- rbe_sample()
  f <- file.path(d, "view.xlsx")
  tfl_write_spec_xlsx(d, f)
  rbe_edit(f, "tokens", function(x) {
    x$value[x$name == "OUTPUT_POPULATION"] <- "Edited population"
    x
  })
  r <- tfl_import_spec_xlsx(d, f, write = FALSE)
  expect_true(all(c("changes", "added", "missing", "ignored", "files") %in% names(r)))
  expect_true(any(r$changes$sheet == "tokens" & r$changes$to == "Edited population"))
  # (write = FALSE: the files stay as they were)
  expect_false(identical(tfl_read_outputs(d)[["T-14-1-1"]]$tokens$OUTPUT_POPULATION,
                         "Edited population"))
})

test_that("SR0607 tfl_import_spec_xlsx() puts the edited workbook back into the YAML files", {
  skip_if_not_installed("openxlsx")
  d <- rbe_sample()
  f <- file.path(d, "view.xlsx")
  tfl_write_spec_xlsx(d, f)
  rbe_edit(f, "titles", function(x) {
    x$center[x$line == "2"] <- "Demographics (edited)"
    x
  })
  tfl_import_spec_xlsx(d, f)
  o <- tfl_read_outputs(d)[["T-14-1-1"]]
  expect_identical(o$page$titles[["2"]]$center, "Demographics (edited)")
})

test_that("SR0608 tfl_import_spec_xlsx() checks the workbook's grammar: a line number it does not know stops", {
  skip_if_not_installed("openxlsx")
  d <- rbe_sample()
  f <- file.path(d, "view.xlsx")
  tfl_write_spec_xlsx(d, f)
  rbe_edit(f, "titles", function(x) {
    x$line[1L] <- "first"
    x
  })
  expect_error(tfl_import_spec_xlsx(d, f, write = FALSE), "line")
})

test_that("SR0609 the study_codelists sheet, edited, is the study's code list in defaults.yml", {
  d <- rbe_study()
  sh <- suppressMessages(tfl_sheets_from_yaml(d))
  expect_identical(sh$study_codelists$label, c("Female", "Male"))
  sh$study_codelists$label[sh$study_codelists$value == "F"] <- "Women"
  to <- rbe_to_yaml(sh)
  expect_identical(tfl_read_study_spec(to)$codelists$SEX[["F"]], "Women")
})

test_that("SR0611 a workbook with an old form stops the import", {
  skip_if_not_installed("openxlsx")
  d <- rbe_sample()
  f <- file.path(d, "view.xlsx")
  tfl_write_spec_xlsx(d, f)
  # (a page configuration of the old sheets: an `@<name>` scope)
  rbe_edit(f, "titles", function(x) {
    x[nrow(x) + 1L, ] <- NA
    x$output_id[nrow(x)] <- "@old"
    x$line[nrow(x)] <- "1"
    x$center[nrow(x)] <- "Old"
    x
  })
  expect_error(tfl_import_spec_xlsx(d, f, write = FALSE), "@old")
})

test_that("SR0884 tfl_import_spec_xlsx() returns each change as one row: sheet, key, column, from, to", {
  skip_if_not_installed("openxlsx")
  d <- rbe_sample()
  f <- file.path(d, "view.xlsx")
  tfl_write_spec_xlsx(d, f)
  rbe_edit(f, "tokens", function(x) {
    x$value[x$name == "OUTPUT_POPULATION"] <- "Edited population"
    x
  })
  rbe_edit(f, "titles", function(x) {
    x$center[x$line == "2"] <- "Demographics (edited)"
    x
  })
  r <- tfl_import_spec_xlsx(d, f, write = FALSE)
  expect_named(r$changes, c("sheet", "key", "column", "from", "to"))
  expect_identical(nrow(r$changes), 2L)
  expect_identical(sort(r$changes$sheet), c("titles", "tokens"))
  expect_identical(r$changes$key[r$changes$sheet == "titles"], "T-14-1-1 / 2")
})

test_that("SR0613 tfl_spec_columns() says what each column of the workbook means", {
  x <- tfl_spec_columns()
  expect_named(x, c("sheet", "column", "description", "example"))
  expect_true(nrow(x) > 0L)
  one <- tfl_spec_columns("analyses")
  expect_true(all(one$sheet == "analyses"))
  expect_true("variables" %in% one$column)
})

test_that("SR0614 the study's sheets are converted into the YAML SPEC", {
  d <- rbe_sample()
  sh <- suppressMessages(tfl_sheets_from_yaml(d))
  to <- rbe_to_yaml(sh)
  expect_true(file.exists(file.path(to, "spec", "outputs", "T-14-1-1.yml")))
  o <- tfl_read_outputs(to)[["T-14-1-1"]]
  expect_identical(o$id, "T-14-1-1")
  expect_s3_class(tfl_read_study_spec(to), "tfl_study_spec")
})

test_that("SR0615 an existing YAML file is written over only with overwrite = TRUE", {
  d <- rbe_sample()
  sh <- suppressMessages(tfl_sheets_from_yaml(d))
  to <- rbe_to_yaml(sh)
  expect_error(suppressMessages(tfl_yaml_from_sheets(sh, to)), "overwrite = TRUE")
  expect_no_error(suppressMessages(tfl_yaml_from_sheets(sh, to, overwrite = TRUE)))
})

test_that("SR0616 what the sheets cannot move is written to spec/_not_converted.yml", {
  d <- rbe_study()
  writeLines(c("adam_meta:", "  variables:",
               "    - {dataset: ADSL, variable: SEX, codelist: CL.SEX}",
               "  codelists:",
               "    - {codelist: CL.SEX, name: Sex, value: F, decode: Female, order: 1}"),
             file.path(d, "spec", "defaults.yml"), sep = "\n")
  sh <- suppressMessages(tfl_sheets_from_yaml(d))
  to <- rbe_to_yaml(sh)
  nc <- yaml::read_yaml(file.path(to, "spec", "_not_converted.yml"))$not_converted
  expect_true(length(nc) > 0L)
  expect_true(all(c("sheet", "reason") %in% names(nc[[1L]])))
  expect_true("adam_meta" %in% vapply(nc, function(e) e$sheet, ""))
})

test_that("SR0617 a figure comes back as the designer's definition (design) or as its items (items)", {
  d <- rbe_study()
  writeLines(c("id: F-1", "kind: figure", "label: Fig one", "common: {population: SAF}",
               "template: {name: [tflspec_v1/standard_letter, tflspec_v1/standard_figure_style]}",
               "data:", "  steps:", "    - {step: read, dataset: ADSL}",
               "content:", "  - ggplot: {data: data, mapping: {x: AGE, y: AGE}}",
               "  - geom_point: {size: 2}"),
             file.path(d, "spec", "outputs", "F-1.yml"))
  a <- tfl_read_outputs(d)[["F-1"]]
  sh <- suppressMessages(tfl_sheets_from_yaml(d))
  for (fg in c("design", "items")) {
    to <- rbe_to_yaml(sh, figures = fg)
    expect_identical(tfl_read_outputs(to)[["F-1"]]$content, a$content, info = fg)
  }
})

test_that("SR0618 a report with no template cell takes its kind's standard template of the series", {
  d <- rbe_sample()
  sh <- suppressMessages(tfl_sheets_from_yaml(d))
  sh$planner$template <- NULL
  sh$table$report$template <- NA_character_
  to <- rbe_to_yaml(sh, series = "tflspec_v1")
  expect_identical(tfl_read_outputs(to)[["T-14-1-1"]]$template,
                   list(name = "tflspec_v1/standard_letter+standard_table_style"))
})

test_that("SR0619 with no series given, the one series copied into the study is used", {
  d <- rbe_sample()
  sh <- suppressMessages(tfl_sheets_from_yaml(d))
  sh$table$report$template <- NA_character_
  to <- rbe_to_yaml(sh)
  expect_identical(tfl_read_outputs(to)[["T-14-1-1"]]$template,
                   list(name = "tflspec_v1/standard_letter+standard_table_style"))
})

test_that("SR0620 with no series given and none or two copied into the study, the conversion stops", {
  d <- rbe_sample()
  sh <- suppressMessages(tfl_sheets_from_yaml(d))
  sh$table$report$template <- NA_character_
  none <- withr::local_tempdir()
  expect_error(suppressMessages(tfl_yaml_from_sheets(sh, none)), "series")
  two <- withr::local_tempdir()
  copy_series_templates(two, series = "tflspec_v1")
  other <- file.path(two, "spec", "series", "other")
  dir.create(other)
  file.copy(list.files(file.path(two, "spec", "series", "tflspec_v1"), full.names = TRUE), other,
            recursive = TRUE)
  sy <- file.path(other, "series.yml")
  writeLines(sub("^name: tflspec_v1$", "name: other", readLines(sy)), sy)
  expect_error(suppressMessages(tfl_yaml_from_sheets(sh, two)), "series")
})

test_that("SR0621 the YAML SPEC is made into the sheets", {
  d <- rbe_sample()
  sh <- suppressMessages(tfl_sheets_from_yaml(d))
  expect_true(all(c("table", "planner", "ard", "listing", "figures", "study", "templates",
                    "study_codelists") %in% names(sh)))
  expect_true("T-14-1-1" %in% sh$planner$output_id)
  expect_true("T-14-1-1" %in% sh$ard$analyses$output_id)
})

test_that("SR0622 a report that uses a template is a row of the templates sheet, and stays one", {
  d <- rbe_study()
  writeLines(c("id: T-9", "kind: table", "label: Summary", "common: {population: SAF}",
               "template: {name: tflspec_v1/tflspec_summary, by: TRT01A, continuous: [AGE]}"),
             file.path(d, "spec", "outputs", "T-9.yml"))
  sh <- suppressMessages(tfl_sheets_from_yaml(d))
  expect_identical(sh$templates$output_id, "T-9")
  expect_identical(sh$templates$template, "tflspec_v1/tflspec_summary")
  to <- rbe_to_yaml(sh)
  o <- tfl_read_outputs(to)[["T-9"]]
  expect_identical(o$template$name, "tflspec_v1/tflspec_summary")
  expect_identical(o$template$args$continuous, "AGE")
})

test_that("SR0623 the column of a table sheet for the column header's values is col_header_values", {
  expect_true("col_header_values" %in% tfl_spec_columns("tables")$column)
  sp <- tfl_table_spec(tables = data.frame(cols = "BGRADE", col_header_values = "n = page | N = table"))
  expect_identical(tflspec:::.ard_spec_table_args(sp)$col_header_values, list(n = "page", N = "table"))
})

test_that("SR0631 a table argument the sheets cannot write is kept as YAML in content_more", {
  d <- rbe_study()
  writeLines(c("id: T-2", "kind: table", "label: Two", "common: {population: SAF}",
               "template: {name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]}",
               "content:",
               "  - normalize_ard: {keys: [TRT01A], drop_key_variables: true}",
               "  - table_plan: {cols: TRT01A, rows: {group: variable}}"),
             file.path(d, "spec", "outputs", "T-2.yml"))
  sh <- suppressMessages(tfl_sheets_from_yaml(d))
  tb <- sh$table$tables
  expect_match(tb$content_more[tb$output_id %in% "T-2"], "drop_key_variables: true", fixed = TRUE)
})

test_that("SR0632 an argument the sheets write in another form is marked !sheet in content_more", {
  d <- rbe_sample()
  sh <- suppressMessages(tfl_sheets_from_yaml(d))
  tb <- sh$table$tables
  expect_match(tb$content_more[tb$output_id %in% "T-14-1-1"], "AGE: !sheet", fixed = TRUE)
  # (the value is read from the sheet: its label is on the variables sheet)
  v <- sh$table$variables
  expect_true("Age (years)" %in% v$label[v$output_id %in% "T-14-1-1"])
})

test_that("SR0634 tfl_read_toc() reads a TOC file through a map of its columns", {
  f <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("No.,Kind,Title,Population",
               "T-14-1-1,Table,Demographic Characteristics,Safety Population",
               "F-14-2-1,Fig,Mean Systolic Blood Pressure,Safety Population"), f)
  sp <- tfl_read_toc(f, map = c(output_id = "No.", type = "Kind", title = "Title",
                                population = "Population"))
  expect_s3_class(sp, "tfl_table_spec")
  expect_identical(sp$report$output_id, c("T-14-1-1", "F-14-2-1"))
  expect_identical(sp$report$type, c("table", "figure"))
})
