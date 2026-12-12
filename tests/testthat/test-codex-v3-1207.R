# The Codex review of spec-v3 against next (dev-rep docs/review/
# codex-spec-v3-2026-12-07.md), the findings fixed in tflspec.  Fictional
# data only (the package's sample study).

cx_dir <- function() system.file("extdata", "spec-yaml", package = "tflspec")
cx_study_copy <- function() {
  d <- withr::local_tempdir(.local_envir = parent.frame())
  file.copy(list.files(cx_dir(), full.names = TRUE), d, recursive = TRUE)
  d
}

test_that("a table's own R content is written after a company's normalization, not stopped (H1)", {
  s <- tfl_read_study_spec(cx_dir())
  o <- tfl_read_outputs(cx_dir())[["T-14-1-1"]]
  o$content <- structure("plan <- table_plan(data)", class = "tfl_r")
  r <- list(id = "T-14-1-1", type = "table", program = "T-14-1-1.R", file = "T-14-1-1.rtf",
            output = o, process = NA_character_, ard_object = "ard",
            steps = list(data = NA_character_, content = NA_character_))
  std <- list(code_templates = data.frame(name = "table_process",
                                          code = "data <- normalize_ard(ard, overall = TRUE)"))
  code <- tfl_report_program(r, study = s, standards = std)
  expect_false(any(grepl("does not hold", code, fixed = TRUE)))
  expect_true(any(grepl("plan <- table_plan(data)", code, fixed = TRUE)))
})

test_that("a template's `style:` naming a built-in look of before the series stops, saying where it went (H2)", {
  for (sty in c("tfl_small", "tfl_standard")) {
    e <- tryCatch(tfl_output("T-9", "table", label = "Demographics", common = list(population = "SAF"),
                             template = list(name = "demog", style = sty, by = "TRT01A")),
                  error = function(e) e)
    expect_s3_class(e, "tflspec_old_form")
    expect_identical(e$form, "template_style_name")
    expect_match(conditionMessage(e), sty, fixed = TRUE)
  }
  expect_match(conditionMessage(tryCatch(
    tfl_output("T-9", "table", template = list(name = "demog", style = "tfl_small")),
    error = function(e) e)), "small_letter", fixed = TRUE)
  # (a style of the series is read as it was)
  expect_no_error(tfl_output("T-9", "table", label = "Demographics", common = list(population = "SAF"),
                             template = list(name = "demog", style = "small_letter", by = "TRT01A")))
})

test_that("the flat workbook's import stops on a report's `pattern` and `extends` cells, as the converter does (M4)", {
  d <- cx_study_copy()
  x <- file.path(withr::local_tempdir(), "flat.xlsx")
  suppressMessages(tfl_write_spec_xlsx(d, x))
  for (cell in list(c("pattern", "@compact", "sheet_pattern"), c("extends", "none", "report_extends"))) {
    wb <- openxlsx::loadWorkbook(x)
    openxlsx::addWorksheet(wb, "report")
    df <- data.frame(output_id = "T-14-1-1", type = "table")
    df[[cell[1L]]] <- cell[2L]
    openxlsx::writeData(wb, "report", df)
    x2 <- file.path(dirname(x), paste0(cell[1L], ".xlsx"))
    openxlsx::saveWorkbook(wb, x2, overwrite = TRUE)
    e <- tryCatch(suppressMessages(tfl_import_spec_xlsx(d, x2, write = TRUE)), error = function(e) e)
    expect_s3_class(e, "tflspec_old_form")
    expect_identical(e$form, cell[3L])
  }
  # (and nothing was written into the report's page)
  expect_null(yaml::read_yaml(file.path(d, "outputs", "T-14-1-1.yml"))$page$report)
})

test_that("a report token given as '' stays '' through the flat workbook (tflplanner M5)", {
  d <- cx_study_copy()
  f <- file.path(d, "outputs", "T-14-1-1.yml")
  o <- tfl_read_output(f)
  o$tokens <- list(STATUS = "")
  tfl_write_output(o, f)
  x <- file.path(withr::local_tempdir(), "flat.xlsx")
  suppressMessages(tfl_write_spec_xlsx(d, x))
  r <- suppressMessages(tfl_import_spec_xlsx(d, x, write = TRUE))
  expect_identical(nrow(r$changes[r$changes$sheet %in% "tokens", , drop = FALSE]), 0L)
  expect_identical(yaml::read_yaml(f)$tokens, list(STATUS = ""))
})

test_that("a report token given as '' stays '' through the sheets, so its code is made (tflplanner H1)", {
  s <- tfl_read_study_spec(cx_dir())
  o <- tfl_read_outputs(cx_dir())[["T-14-1-1"]]
  o$tokens <- list(CUTOFF = "")
  o$page <- list(footer = list(`1` = list(left = "Cut-off {CUTOFF}")))
  sh <- suppressWarnings(suppressMessages(tfl_sheets_from_spec(s, list(`T-14-1-1` = o))))
  to <- withr::local_tempdir()
  copy_series_templates(to, series = "tflspec_v1")
  suppressWarnings(suppressMessages(tfl_yaml_from_sheets(sh, to, overwrite = TRUE)))
  o2 <- tfl_read_outputs(to)[["T-14-1-1"]]
  expect_identical(o2$tokens, list(CUTOFF = ""))
  expect_no_error(tfl_report_code(o2, study = tfl_read_study_spec(to)))
})

test_that("a study token given as '' stays '' in study.yml through the sheets", {
  s <- tfl_read_study_spec(cx_dir())
  s$study$tokens <- list(STUDY_NOTE = "")
  sh <- suppressWarnings(suppressMessages(tfl_sheets_from_spec(s, list(`T-14-1-1` = tfl_read_outputs(cx_dir())[["T-14-1-1"]]))))
  to <- withr::local_tempdir()
  copy_series_templates(to, series = "tflspec_v1")
  suppressWarnings(suppressMessages(tfl_yaml_from_sheets(sh, to, overwrite = TRUE)))
  expect_identical(yaml::read_yaml(file.path(to, "study.yml"))$tokens$STUDY_NOTE, "")
  # (deleting the row drops it)
  tk <- sh$table$tokens
  sh$table$tokens <- tk[!(is.na(tk$output_id) & tk$name %in% "STUDY_NOTE"), , drop = FALSE]
  suppressWarnings(suppressMessages(tfl_yaml_from_sheets(sh, to, overwrite = TRUE)))
  expect_null(yaml::read_yaml(file.path(to, "study.yml"))$tokens$STUDY_NOTE)
})
