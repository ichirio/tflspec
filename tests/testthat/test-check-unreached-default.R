# SR1387 (K30)
# tfl_check_spec(build = TRUE): a cell template of the report's own (`default`,
# or a bare one) that its ARD rows never reach is a warning row.  Fictional
# data only: the package's sample ADSL.

ud_study <- function(d) {
  dir.create(file.path(d, "adam"), recursive = TRUE)
  haven::write_xpt(tflspec:::.ai_chr(tflspec::adsl), file.path(d, "adam", "adsl.xpt"))
  .test_study_init(d, adam = "adam", study_id = "UD-1")
  # (the package's own series: its style_table has the `categorical` cell template)
  copy_series_templates(d, series = "tflspec_v1")
  d
}

# A report on the style: the study information (one fact a row, its value text) or the
# age by arm; `cells` the lines of its plan_cells
ud_report <- function(d, id, cells, info = TRUE) {
  head <- c("spec_version: 3", paste0("id: ", id), "kind: table", "label: A report", "template:",
            "  name: [tflspec_v1/page_standard, tflspec_v1/style_table]")
  analysis <- if (info) c(
    "analysis:", "  - id: INFO", "    label: Study information", "    method: custom", "    dataset: ADSL",
    "    code: !r |-",
    "      facts <- c(\"MedDRA version\" = \"Version 26.1\", \"Data cut-off\" = \"2026-06-26\")",
    "      cards::as_card(dplyr::tibble(",
    "        variable = \"INFO\", variable_level = as.list(names(facts)),",
    "        context = \"study_info\", stat_name = \"value\", stat_label = \"Value\",",
    "        stat = as.list(unname(facts)), fmt_fun = list(NULL),",
    "        warning = list(NULL), error = list(NULL)))") else c(
    "analysis:", "  - id: AGE", "    label: Age", "    method: continuous", "    dataset: ADSL",
    "    variables: [AGE]", "    by: [TRT01A]")
  plan <- c("content:", "  - table_plan:", paste0("      cols: ", if (info) "context" else "TRT01A"),
            "      rows:", "        group: variable", "  - plan_cells:", paste0("      ", cells),
            "  - plan_col_header:", "      header:", "        - line: '1'", "          cols: row_label",
            "        - line: '1'", "          cols: .values")
  writeLines(c(head, analysis, plan), file.path(d, "spec", "outputs", paste0(id, ".yml")))
  # (a report the table of contents doesn't name is not checked)
  writeLines(c("outputs:", paste0("  - id: ", id), "    kind: table", "    label: A report"),
             file.path(d, "spec", "toc.yml"))
}

ud_rows <- function(d) {
  # (the study's data are read from its folder)
  old <- setwd(d)
  on.exit(setwd(old))
  r <- suppressMessages(suppressWarnings(tfl_check_spec(d, build = TRUE)))
  # (the report is really made, else "no row" would say nothing)
  expect_false(any(r$level %in% "error"))
  r[r$part %in% "build" & r$item %in% "plan_cells.default", , drop = FALSE]
}

test_that("SR1387, K30: a report's default cell template that its rows never reach is a warning; named by the context it is quiet", {
  skip_on_cran()
  for (p in c("haven", "cards", "rtfreporter")) skip_if_not_installed(p)
  d <- ud_study(file.path(tempdir(), "ud-1"))
  on.exit(unlink(d, recursive = TRUE))
  # the style's `categorical` template goes before `default`: the cells print "-"
  ud_report(d, "T-1", "default: '{value}'")
  r <- ud_rows(d)
  expect_identical(r$output_id, "T-1")
  expect_identical(r$level, "warning")
  expect_match(r$message, "2 values of INFO (context study_info) are printed nowhere", fixed = TRUE)
  expect_match(r$message, "the `categorical` cell template of `style_table`", fixed = TRUE)
  expect_match(r$message, "`study_info: ...`", fixed = TRUE)
  # named by the context: nothing to say
  ud_report(d, "T-1", "study_info: '{value}'")
  expect_identical(nrow(ud_rows(d)), 0L)
})

test_that("no warning for a default some rows reach, nor for a statistic the report only computes", {
  skip_on_cran()
  for (p in c("haven", "cards", "rtfreporter")) skip_if_not_installed(p)
  d <- ud_study(file.path(tempdir(), "ud-2"))
  on.exit(unlink(d, recursive = TRUE))
  # AGE's continuous rows reach `default` ({mean}); its other statistics (sd, median ...) are computed only
  ud_report(d, "T-2", "default: '{mean}'", info = FALSE)
  expect_identical(nrow(ud_rows(d)), 0L)
})

test_that("rtfreporter's note of the unused ARD rows is read back (a changed format fails here, not quietly in the check)", {
  skip_on_cran()
  for (p in c("haven", "cards", "rtfreporter")) skip_if_not_installed(p)
  d <- ud_study(file.path(tempdir(), "ud-3"))
  on.exit(unlink(d, recursive = TRUE))
  ud_report(d, "T-3", "default: '{value}'")
  st <- tfl_read_study_spec(d)
  old <- setwd(d)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  o <- tfl_read_outputs(d)[["T-3"]]
  notes <- new.env()
  tflspec:::.output_write_rtf(o, tflspec:::.output_build_content(o, st), st, tempfile(fileext = ".rtf"),
                              notes = notes)
  ig <- tflspec:::.unused_rows_read(notes$msgs)
  expect_identical(ig$context, "study_info")
  expect_identical(ig$stat_name, "value")
  expect_identical(ig$rows, 2L)
  # the check says where the template that went before stands
  expect_identical(tflspec:::.cell_templates_before(o, st), c(categorical = "style_table"))
})

test_that(".output_write_rtf(): a message goes to the notes, a warning and an error reach the caller as before", {
  local_mocked_bindings(tfl_report = function(...) NULL)
  local_mocked_bindings(generate_rtfreport = function(...) {
    message("a note")
    warning("a warning")
    stop("an error")
  }, .package = "rtfreporter")
  notes <- new.env()
  f <- tempfile(fileext = ".rtf")
  expect_warning(expect_error(tflspec:::.output_write_rtf(NULL, NULL, NULL, f, notes = notes), "an error"),
                 "a warning")
  expect_identical(notes$msgs, "a note\n")
  # (no notes asked for: the message is muffled, the rest as above)
  expect_warning(expect_error(tflspec:::.output_write_rtf(NULL, NULL, NULL, f), "an error"), "a warning")
})
