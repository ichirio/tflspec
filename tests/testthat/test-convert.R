# The conversion of a study's sheets to the YAML spec

# a small study folder as tflplanner writes one: a table and a report
# workbook (with the _tflplanner sheet), the ARD as JSON, a listing
# workbook, a figure design
conv_study <- function(dir) {
  spec <- file.path(dir, "spec")
  dir.create(file.path(spec, "figures"), recursive = TRUE)
  write_study_yml(dir, c("study_id: CV-1", "title: A study", "phase: '2'", "created: '2026-10-14'",
               "tflplanner: 0.0.2.9222"))
  tb <- list(
    tables = data.frame(output_id = "T-1", cols = "ARM", rows = "group = variable",
                        stringsAsFactors = FALSE),
    cells = data.frame(output_id = "T-1", variable = "continuous", row = "n",
                       template = "{N}", stringsAsFactors = FALSE),
    codelists = data.frame(output_id = c("T-1", "T-1", "T-1"), variable = c("SEX", "ARM", "ARM"),
                           value = c("F", "A", "B"), label = c("Female", "Arm A", "Arm B"),
                           order = c("1", "1", "2"), stringsAsFactors = FALSE))
  tfl_write_table_spec(tfl_table_spec(tb), file.path(spec, "table_spec.xlsx"))
  rp <- list(
    report = data.frame(output_id = c(NA, "T-1", "L-1"), type = c("table", "table", "listing"),
                        file = c("{output_id}.rtf", NA, NA), template = c(NA, "tflspec_v1/page_small+style_table", NA),
                        stringsAsFactors = FALSE),
    header = data.frame(output_id = c("T-1", "T-1"), line = c("1", "2"),
                        left = c("Acme", "Protocol: {STUDY_ID}"), right = c("DRAFT", NA),
                        stringsAsFactors = FALSE),
    footer = data.frame(output_id = c("T-1", "T-1"), line = c("99", "1"),
                        left = c("{PROGRAM}", "SD = Standard Deviation."), stringsAsFactors = FALSE),
    tokens = data.frame(output_id = c("T-1", "T-1"), name = c("COMPANY", "OUTPUT_TITLE"),
                        value = c("Acme", "Demographics"), stringsAsFactors = FALSE))
  wb <- openxlsx::createWorkbook()
  for (s in names(rp)) { openxlsx::addWorksheet(wb, s); openxlsx::writeData(wb, s, rp[[s]], keepNA = FALSE) }
  openxlsx::addWorksheet(wb, "_tflplanner")
  openxlsx::writeData(wb, "_tflplanner", data.frame(
    output_id = c(NA, "T-1", "L-1"), description = c("(every report)", "Demographics", "AEs"),
    setup_code = c("library(cards)\noptions(warn = 1)", NA, NA),
    process_code = c(NA, "tbl |> dplyr::filter(!is.na(level))", NA),
    section = c(NA, "14.1", "16.2"), population = c(NA, "SAF", NA),
    datasets = c(NA, NA, NA), batches = c(NA, "Topline | Final", NA), stringsAsFactors = FALSE), keepNA = FALSE)
  openxlsx::saveWorkbook(wb, file.path(spec, "report_spec.xlsx"))
  writeLines(c(
    '{"study": {"key": ["id"], "value": ["USUBJID"]},',
    ' "datasets": {"dataset": ["ADSL"], "level": ["ADaM"], "path": ["data/adam/adsl.rds"], "derive": [null]},',
    ' "populations": {"population_id": ["SAF"], "dataset": ["ADSL"], "where": ["SAFFL == \\"Y\\""], "derive": [null], "label": ["Safety Analysis Set"]},',
    ' "analysis_data": {"output_id": ["T-1"], "data_id": ["adsl_sub"], "from": ["ADSL"], "population_id": ["SAF"], "subjects_in": [null], "where": [null], "add": [null], "derive": [null], "keep": [null], "distinct": [null], "code": [null]},',
    ' "analyses": {"output_id": ["T-1", "T-1"], "analysis_id": ["BIGN", "AGE"], "parent": [null, null], "label": [null, null],',
    '   "method": ["categorical", "continuous"], "data": ["adsl_sub", "adsl_sub"], "dataset": [null, null], "population_id": [null, null],',
    '   "where": [null, null], "by": [null, "ARM"], "strata": [null, null], "variables": ["ARM", "AGE"], "statistics": [null, "N | mean | sd"],',
    '   "denominator": [null, null], "formats": [null, null], "args": [null, "conf.level = 0.9"], "post": [null, null], "code": [null, null],',
    '   "purpose": [null, null], "reason": [null, null]}}'), file.path(spec, "ard_definition.json"))
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "listings")
  openxlsx::writeData(wb, "listings", data.frame(output_id = "L-1", type = "multiline", dataset = "ADAE",
                                                 where = "TRTEMFL == \"Y\"", sort = "USUBJID | ASTDT", max_rows = "22",
                                                 stringsAsFactors = FALSE))
  openxlsx::addWorksheet(wb, "listing_cols")
  openxlsx::writeData(wb, "listing_cols", data.frame(output_id = c("L-1", "L-1"), vars = c("USUBJID", "AEBODSYS | AEDECOD"),
                                                     label = c("Subject", "SOC/PT"), width = c("14", "40"),
                                                     collapse_repeats = c("TRUE", NA), stringsAsFactors = FALSE), keepNA = FALSE)
  openxlsx::addWorksheet(wb, "figures")
  openxlsx::saveWorkbook(wb, file.path(spec, "listing_figure_spec.xlsx"))
  writeLines(c("template: km_simple", "data:", "- step: read", "  dataset: ADTTE", "plot:", "  x_label: Time", "  x_log: yes",
               "layers:", "- layer: km_curve", "  linewidth: 0.3", "- layer: hline", "  yintercept: 0.5"),
             file.path(spec, "figures", "F-1.yml"))
  dir
}

test_that("a study's sheets convert to the YAML files, the rest is listed", {
  skip_if_not_installed("openxlsx")
  from <- conv_study(withr::local_tempdir())
  to <- withr::local_tempdir()
  copy_series_templates(to, series = "tflspec_v1")
  r <- tfl_convert_sheets_to_yaml(from, to, overwrite = TRUE)
  rel <- sub(paste0("^", normalizePath(to, "/"), "/"), "", normalizePath(r$files, "/"))
  # (the sheets hold reports only: nothing is written into the copied series)
  expect_setequal(rel, c("study.yml", "spec/data.yml", "spec/defaults.yml",
                         "spec/outputs/T-1.yml", "spec/outputs/L-1.yml",
                         "spec/outputs/F-1.yml", "spec/toc.yml", "spec/_not_converted.yml"))
  # study.yml: the meta without the stamps, the keys, the setup as !r
  st <- yaml::read_yaml(file.path(to, "study.yml"), handlers = tflspec:::.yaml_handlers())
  expect_identical(st$study_id, "CV-1")
  expect_null(st$tflplanner)
  expect_identical(st$keys$id, "USUBJID")
  expect_identical(st$spec_version, tflspec:::.spec_version)
  # every report's file: the report sheet's study row
  expect_identical(st$settings$file, "{output_id}.rtf")
  expect_true("tflspec" %in% names(st$packages))
  expect_s3_class(st$setup, "tfl_r")
  # data.yml: the catalog, where as !r, label kept
  dt <- yaml::read_yaml(file.path(to, "spec", "data.yml"), handlers = tflspec:::.yaml_handlers())
  expect_identical(dt$datasets[[1L]]$dataset, "ADSL")
  expect_identical(dt$populations[[1L]]$id, "SAF")
  expect_s3_class(dt$populations[[1L]]$where, "tfl_r")
  expect_identical(dt$populations[[1L]]$label, "Safety Analysis Set")
  # the study spec reads what was written
  s <- tfl_read_study_spec(to)
  expect_null(s$study$tokens)
  expect_null(s$study$settings$style)
  # (the study writes no list of its own: its lists are its series copy's)
  expect_identical(names(s$codelists), c("SEX", "AGEGR1", "RACE", "ETHNIC"))
  expect_true(all(attr(s$codelists, "from") == "series tflspec_v1"))
  expect_null(yaml::read_yaml(file.path(to, "spec", "defaults.yml"))$codelists)
  expect_length(s$patterns, 0L)
  expect_identical(vapply(s$toc$outputs, `[[`, "", "id"), c("T-1", "L-1", "F-1"))
  expect_identical(s$toc$outputs[[1L]]$sets, c("Topline", "Final"))
  expect_identical(s$toc$outputs[[1L]]$section, "14.1")
  # the table: its template cell's style, its ARD analyses as maps, lists split, R as !r
  outs <- tfl_read_outputs(to)
  t1 <- outs[["T-1"]]
  expect_identical(t1$kind, "table")
  expect_null(t1$extends)
  expect_identical(t1$template, list(name = "tflspec_v1/page_small+style_table"))
  # (a report of no template cell: its kind's standard style)
  expect_identical(outs[["L-1"]]$template, list(name = "tflspec_v1/page_standard"))
  expect_identical(outs[["F-1"]]$template, list(name = "tflspec_v1/page_standard+style_figure"))
  # (its set on its subjects row, A2-T: never `common:`)
  expect_null(t1$common$population)
  expect_identical(t1$ard$analysis_data[[1L]]$population, "SAF")
  expect_identical(t1$data$source, "ard")
  expect_identical(t1$ard$analysis_data[[1L]]$id, "adsl_sub")
  expect_identical(t1$ard$analyses[[2L]]$id, "AGE")
  expect_identical(t1$ard$analyses[[2L]]$statistics, c("N", "mean", "sd"))
  expect_s3_class(t1$ard$analyses[[2L]]$args, "tfl_r")
  expect_identical(t1$data$object, "ard")
  expect_s3_class(t1$data$steps[[1L]], "tfl_r")
  expect_identical(t1$codelists$ARM[[2L]]$label, "Arm B")
  expect_identical(t1$codelists$SEX[[1L]]$label, "Female")
  # the content through the package's bridge from the sheets
  expect_true(length(t1$content) > 0L)
  expect_identical(t1$content[[1L]]$fn, "table_plan")
  # the report's own lines and tokens: a row on a fixed line's number changes
  # that line of its style (header first from 1, footer last ending at 99;
  # review 2026-12-06 C, M1), any other number is a body line
  expect_identical(t1$page$header$first[["1"]]$left, "Acme")
  expect_identical(t1$page$header$first[["2"]]$left, "Protocol: {STUDY_ID}")
  expect_identical(t1$page$footer[["1"]]$left, "SD = Standard Deviation.")
  expect_identical(t1$page$footer$last[["1"]]$left, "{PROGRAM}")
  expect_identical(t1$tokens$OUTPUT_TITLE, "Demographics")
  expect_identical(tfl_resolve_output(t1, s)$tokens$OUTPUT_TITLE, "Demographics")
  # the listing: its data, its columns as items, its spec and pages
  l1 <- outs[["L-1"]]
  expect_identical(l1$kind, "listing")
  # (its records: a data row of the sheet's dataset, condition and order, which
  # it prints, spec 9-3)
  expect_identical(l1$data, list(source = "dataset", data = "adae_sub"))
  lr1 <- l1$ard$analysis_data
  expect_length(lr1, 1L)
  expect_identical(lr1[[1L]][c("id", "from", "arrange")],
                   list(id = "adae_sub", from = "ADAE", arrange = c("USUBJID", "ASTDT")))
  expect_identical(as.character(lr1[[1L]]$where), "TRTEMFL == \"Y\"")
  expect_s3_class(lr1[[1L]]$where, "tfl_r")
  expect_false(any(grepl("^  (source|dataset|sort):", readLines(file.path(to, "spec", "outputs", "L-1.yml")))))
  fns <- vapply(l1$content, `[[`, "", "fn")
  expect_identical(fns, c("plan_listing", "plan_paginate_rows"))
  cols <- l1$content[[1L]]$args$cols
  expect_length(cols, 2L)
  expect_s3_class(cols[[2L]], "tfl_call")
  expect_identical(cols[[2L]]$fn, "listing_col")
  expect_identical(cols[[2L]]$args$vars, c("AEBODSYS", "AEDECOD"))
  expect_identical(cols[[1L]]$args$collapse_repeats, TRUE)
  expect_identical(l1$content[[1L]]$args$type, "multiline")
  expect_identical(l1$content[[2L]]$args$max_rows, 22L)
  # the figure: its steps under data, its layers as items, plot beside
  f1 <- outs[["F-1"]]
  expect_identical(f1$kind, "figure")
  expect_identical(f1$data$source, "code")
  expect_identical(f1$data$steps[[1L]]$dataset, "ADTTE")
  expect_identical(vapply(f1$content, `[[`, "", "fn"), c("km_curve", "hline"))
  expect_identical(f1$plot$x_label, "Time")
  # an old design is read as the designer read it (YAML 1.1: yes is TRUE)
  expect_identical(f1$plot$x_log, TRUE)
  # what was not converted is listed: the contents without a bridge, the R cells
  nc <- r$not_converted
  expect_true(any(nc$column == "args" & nc$output == "T-1"))
  expect_true(file.exists(file.path(to, "spec", "_not_converted.yml")))
  # a bridge fills the content
  r2 <- tfl_convert_sheets_to_yaml(from, to, overwrite = TRUE,
    content_fn = function(sp, id) list(tfl_item("table_plan", list(cols = "ARM"))))
  expect_identical(tfl_read_outputs(to)[["T-1"]]$content[[1L]]$fn, "table_plan")
  expect_length(tfl_read_outputs(to)[["T-1"]]$content, 1L)
  # not written over by accident
  expect_error(tfl_convert_sheets_to_yaml(from, to), "not empty")
})

test_that("the objects route writes what the files route writes", {
  skip_if_not_installed("openxlsx")
  from <- conv_study(withr::local_tempdir())
  a <- withr::local_tempdir(); b <- withr::local_tempdir()
  copy_series_templates(a, series = "tflspec_v1")
  tfl_convert_sheets_to_yaml(from, a, overwrite = TRUE)
  books <- file.path(from, "spec", c("table_spec.xlsx", "report_spec.xlsx"))
  sheets <- list(
    table = tfl_read_table_spec(books),
    planner = tflspec:::.conv_read_planner_sheet(books),
    ard = tflspec:::.conv_read_ard(file.path(from, "spec", "ard_definition.json")),
    listing = tflspec:::.conv_read_lf(file.path(from, "spec", "listing_figure_spec.xlsx")),
    figures = list(`F-1` = yaml::read_yaml(file.path(from, "spec", "figures", "F-1.yml"))),
    study = yaml::read_yaml(file.path(from, "study.yml")))
  copy_series_templates(b, series = "tflspec_v1")
  tfl_yaml_from_sheets(sheets, b, overwrite = TRUE)
  fa <- list.files(a, recursive = TRUE); fb <- list.files(b, recursive = TRUE)
  expect_setequal(fb, fa)
  for (f in setdiff(fa, "spec/_not_converted.yml")) {
    expect_identical(readLines(file.path(b, f)), readLines(file.path(a, f)), info = f)
  }
})

test_that("a hand-written figure's datasets and ARD, and a row's note, go to YAML and back", {
  skip_if_not_installed("openxlsx")
  from <- conv_study(withr::local_tempdir())
  books <- file.path(from, "spec", c("table_spec.xlsx", "report_spec.xlsx"))
  sheets <- list(
    table = tfl_read_table_spec(books),
    planner = tflspec:::.conv_read_planner_sheet(books),
    ard = tflspec:::.conv_read_ard(file.path(from, "spec", "ard_definition.json")),
    listing = tflspec:::.conv_read_lf(file.path(from, "spec", "listing_figure_spec.xlsx")),
    figures = list(`F-1` = yaml::read_yaml(file.path(from, "spec", "figures", "F-1.yml"))),
    study = yaml::read_yaml(file.path(from, "study.yml")))
  sheets$listing$figures <- data.frame(output_id = "F-1", datasets = "ADSL | ADTTE", ard = "TRUE",
                                       stringsAsFactors = FALSE)
  sheets$ard$analyses$note <- c("why this analysis", rep(NA, nrow(sheets$ard$analyses) - 1L))
  to <- withr::local_tempdir()
  copy_series_templates(to, series = "tflspec_v1")
  tfl_yaml_from_sheets(sheets, to, overwrite = TRUE)
  f1 <- tfl_read_outputs(to)[["F-1"]]
  expect_identical(unlist(f1$data$datasets), c("ADSL", "ADTTE"))
  expect_true(isTRUE(f1$data$ard))
  t1 <- tfl_read_outputs(to)[[sheets$ard$analyses$output_id[1L]]]
  expect_identical(t1$ard$analyses[[1L]]$note, "why this analysis")
  back <- tfl_sheets_from_yaml(to)
  expect_identical(back$listing$figures$datasets, "ADSL | ADTTE")
  expect_identical(back$listing$figures$ard, "TRUE")
  expect_identical(back$ard$analyses$note[1L], "why this analysis")
})

test_that("a figure with no design gets nothing of a table's", {
  skip_if_not_installed("openxlsx")
  from <- conv_study(withr::local_tempdir())
  books <- file.path(from, "spec", c("table_spec.xlsx", "report_spec.xlsx"))
  sheets <- list(
    table = tfl_read_table_spec(books),
    planner = tflspec:::.conv_read_planner_sheet(books),
    ard = tflspec:::.conv_read_ard(file.path(from, "spec", "ard_definition.json")),
    listing = tflspec:::.conv_read_lf(file.path(from, "spec", "listing_figure_spec.xlsx")),
    figures = list(),
    study = yaml::read_yaml(file.path(from, "study.yml")))
  # F-1 without its design file: a figure of no design yet
  sheets$planner[nrow(sheets$planner) + 1L, ] <- NA
  sheets$planner$output_id[nrow(sheets$planner)] <- "F-1"
  r <- sheets$table$report
  r[nrow(r) + 1L, ] <- NA
  r$output_id[nrow(r)] <- "F-1"
  r$type[nrow(r)] <- "figure"
  sheets$table$report <- r
  to <- withr::local_tempdir()
  copy_series_templates(to, series = "tflspec_v1")
  tfl_yaml_from_sheets(sheets, to, overwrite = TRUE)
  f1 <- tfl_read_outputs(to)[["F-1"]]
  expect_identical(f1$kind, "figure")
  expect_identical(f1$data$source, "code")
  expect_length(f1$content, 0L)
  # and back: no figure design for it
  expect_null(tfl_sheets_from_yaml(to)$figures[["F-1"]]$template)
})

test_that("a table of label NA, rows by name, row groups: YAML code = the sheets'", {
  # (a study converted from the workbooks: a label NA, rows by name)
  tb <- list(
    tables = data.frame(output_id = "T-9", cols = "TRT01A", rows = "group = variable", label = "NA",
                        sort = "group | .label", stringsAsFactors = FALSE),
    cells = data.frame(output_id = c("T-9", "T-9"), variable = NA_character_,
                       row = c("n", "ci"),
                       template = c("{n}", "{estimate:.1f} ({conf.low:.1f}, {conf.high:.1f})"),
                       stringsAsFactors = FALSE),
    layout = data.frame(output_id = "T-9", group_col = "variable", group_mode = "row",
                        group_collapse = "TRUE", blank_where = "groups", blank_first = "FALSE",
                        blank_last = "FALSE", pages_max_rows = "30", pages_split = "rows",
                        stringsAsFactors = FALSE),
    columns = data.frame(output_id = "T-9", column = c("row_label", ".values"), rel_width = c("30", "10"),
                         row_title = c("TRUE", NA), stringsAsFactors = FALSE),
    style = data.frame(output_id = "T-9", align_count_pct = "TRUE", stringsAsFactors = FALSE))
  sp <- tfl_table_spec(tb)
  sheets <- list(table = unclass(sp),
                 planner = data.frame(output_id = c(NA, "T-9"), description = c("(every report)", "t"),
                                      setup_code = NA_character_, process_code = NA_character_,
                                      section = NA_character_, population = NA_character_,
                                      datasets = NA_character_, batches = NA_character_,
                                      stringsAsFactors = FALSE),
                 study = list(study_id = "U-1"))
  to <- withr::local_tempdir()
  copy_series_templates(to, series = "tflspec_v1")
  # (the copy's own look taken away: the sheets' program here reads no study)
  clear_series_cards(to)
  tfl_yaml_from_sheets(sheets, to, overwrite = TRUE)
  o <- tfl_resolve_output(tfl_read_outputs(to)[["T-9"]], tfl_read_study_spec(to))
  tp <- Filter(function(it) identical(it$fn, "table_plan"), o$content)
  expect_identical(tp[[1L]]$args$label, NA)
  y <- no_bign(tfl_content_code(o))
  # the same plan as the sheets' (its data normalized first, a step of its own)
  s0 <- trimws(sub("^plan <- table_plan[(]data, ", "table_plan(", no_bign(tfl_table_code(sp, "T-9", data = "data", normalize = FALSE))))
  # (the study's copy of the series is the pristine one: no normalize_ard() of its own,
  # the sheets hold reports only)
  s1 <- trimws(y)
  s1 <- sub("^plan <- table_plan[(]data, ", "table_plan(", s1)
  s1 <- s1[seq(grep("table_plan[(]", s1)[[1L]], length(s1))]
  expect_identical(s1, s0)
})

test_that("an AE table with no ARD definition: its hierarchy from its rows and label, and it runs", {
  skip_if_not_installed("cards")
  # (an AE table whose ARD is made by its own program)
  tb <- list(
    tables = data.frame(output_id = "AE-1", cols = "TRTA", rows = "group1 = AEBODSYS",
                        label = "label = AEDECOD", overall_label = "Any TEAE",
                        sort = ".overall | group1 | .depth | -n | label", col_header_values = "table",
                        stringsAsFactors = FALSE),
    cells = data.frame(output_id = "AE-1", variable = NA, row = NA, template = "{n:d} ({p:.1f%})",
                       stringsAsFactors = FALSE),
    layout = data.frame(output_id = "AE-1", stub_name = "row_label", stub_before = "TRUE",
                        blank_where = "between_groups", blank_first = "TRUE", blank_last = "TRUE",
                        blank_counted = "TRUE", pages_max_rows = "26", pages_split = "group_force",
                        stringsAsFactors = FALSE),
    style = data.frame(output_id = "AE-1", align_count_pct = "TRUE", row_height_twips = "210",
                       stringsAsFactors = FALSE),
    col_header = data.frame(output_id = "AE-1", line = c("1", "1", "2", "2"),
                            cols = c("row_label", ".values", "row_label", ".values"),
                            text = c("", "{col}\r\n(N={n:sum})\r\n n (%)", "System Organ Class", "(N={n})"),
                            border_top = c(NA, "single", NA, NA), stringsAsFactors = FALSE))
  sp <- tfl_table_spec(tb)
  sheets <- list(table = unclass(sp),
                 planner = data.frame(output_id = c(NA, "AE-1"), description = c("(every report)", "ae"),
                                      setup_code = NA_character_, process_code = NA_character_,
                                      section = NA_character_, population = NA_character_,
                                      datasets = NA_character_, batches = NA_character_,
                                      stringsAsFactors = FALSE),
                 study = list(study_id = "U-1"))
  to <- withr::local_tempdir()
  copy_series_templates(to, series = "tflspec_v1")
  # (the copy's own look taken away: the sheets' program here reads no study)
  clear_series_cards(to)
  r <- tfl_yaml_from_sheets(sheets, to, overwrite = TRUE)
  expect_true(any(grepl("hierarchy taken from the table's rows", r$not_converted$reason)))
  o <- tfl_resolve_output(tfl_read_outputs(to)[["AE-1"]], tfl_read_study_spec(to))
  code <- tfl_content_code(o)
  expect_true(any(grepl('normalize_ard(hierarchy = c("AEBODSYS", "AEDECOD"), overall = "Any TEAE")',
                        code, fixed = TRUE)))
  # (a cell's Excel line breaks, CRLF, as the YAML's)
  expect_false(any(grepl("\r", code, fixed = TRUE)))
  expect_true(any(grepl("(N={n:sum})", code, fixed = TRUE)))
  # the plan's verbs as the sheets write them
  # (the sheets' code keeps the cells' CRLF; the YAML's is LF)
  s0 <- gsub("\\r", "", trimws(tfl_table_code(sp, "AE-1")), fixed = TRUE)
  s1 <- trimws(code)
  expect_identical(s1[grep("^plan_sort", s1):length(s1)], s0[grep("^plan_sort", s0):length(s0)])
  # and it runs on an ARD of that shape
  ard <- cards::ard_stack_hierarchical(cards::ADAE, variables = c(AEBODSYS, AEDECOD), by = TRTA,
                                       denominator = cards::ADSL, id = USUBJID, over_variables = TRUE)
  expect_s3_class(tfl_content_run(o, ard), "table_plan")
})

test_that("a table's font size (the report sheet's) is its plan's plan_style(), not rtf_tables()'s", {
  # (rtf_tables(font_size_half_points = ) is deprecated)
  sp <- tfl_table_spec(list(
    tables = data.frame(output_id = "T-8", cols = "TRT", rows = "group = variable",
                        stringsAsFactors = FALSE),
    report = data.frame(output_id = "T-8", type = "table", table_font_size_half_points = "16",
                        stringsAsFactors = FALSE)))
  # the sheets: the plan says it, the document does not
  expect_true(any(grepl("plan_style(font_size_half_points = 16", tfl_table_code(sp, "T-8"), fixed = TRUE)))
  rc <- tfl_report_code(sp, "T-8", content = "plan")
  expect_false(any(grepl("font_size_half_points", rc, fixed = TRUE)))
  # the YAML: the same, in the report's content
  sheets <- list(table = unclass(sp),
                 planner = data.frame(output_id = c(NA, "T-8"), description = c("(every report)", "t"),
                                      setup_code = NA_character_, process_code = NA_character_,
                                      section = NA_character_, population = NA_character_,
                                      datasets = NA_character_, batches = NA_character_,
                                      stringsAsFactors = FALSE),
                 study = list(study_id = "U-1"))
  to <- withr::local_tempdir()
  copy_series_templates(to, series = "tflspec_v1")
  tfl_yaml_from_sheets(sheets, to, overwrite = TRUE)
  # (the sheets say no header or footer: the study's page, its series'
  # standard, is made one with none)
  series_style_put(to, "tflspec_v1", "page_standard", "page", stats::setNames(list(), character()))
  st <- tfl_read_study_spec(to)
  o8 <- tfl_read_outputs(to)[["T-8"]]
  o <- tfl_resolve_output(o8, st)
  expect_identical(Filter(function(it) identical(it$fn, "plan_style"), o$content)[[1L]]$args$font_size_half_points, 16L)
  expect_null(o$page$rtf_tables$font_size_half_points)
  expect_false(any(grepl("font_size_half_points", tfl_report_code(o, content = "plan", study = st), fixed = TRUE)))
  # and back: the style sheet's
  st2 <- tfl_sheets_from_yaml(to)$table$style
  expect_identical(st2$font_size_half_points[st2$output_id %in% "T-8"], "16")
})

test_that("a quoted page cell and a written \n mean in the YAML what they mean in the sheets", {
  sp <- tfl_table_spec(list(
    tables = data.frame(output_id = "T-7", cols = "TRT", rows = "group = variable",
                        stringsAsFactors = FALSE),
    report = data.frame(output_id = "T-7", type = "table", stringsAsFactors = FALSE),
    titles = data.frame(output_id = "T-7", line = c("1", "2"),
                        center = c("Table 7\nDemographics", "\"  Indented\""),
                        stringsAsFactors = FALSE),
    footnotes = data.frame(output_id = "T-7", line = "1", left = "'  Note: {NOTE}'",
                           stringsAsFactors = FALSE),
    tokens = data.frame(output_id = "T-7", name = "NOTE", value = "\" a\nb \"",
                        stringsAsFactors = FALSE)))
  sheets <- list(table = unclass(sp),
                 planner = data.frame(output_id = c(NA, "T-7"), description = c("(every report)", "t"),
                                      setup_code = NA_character_, process_code = NA_character_,
                                      section = NA_character_, population = NA_character_,
                                      datasets = NA_character_, batches = NA_character_,
                                      stringsAsFactors = FALSE),
                 study = list(study_id = "U-1"))
  to <- withr::local_tempdir()
  copy_series_templates(to, series = "tflspec_v1")
  tfl_yaml_from_sheets(sheets, to, overwrite = TRUE)
  # (the sheets say no header or footer: the study's page, its series'
  # standard, is made one with none)
  series_style_put(to, "tflspec_v1", "page_standard", "page", stats::setNames(list(), character()))
  st <- tfl_read_study_spec(to)
  o <- tfl_read_outputs(to)[["T-7"]]
  # the YAML holds the text itself
  expect_identical(o$page$titles[["1"]]$center, "Table 7\nDemographics")
  expect_identical(o$page$titles[["2"]]$center, "  Indented")
  expect_identical(o$page$footnotes[["1"]]$left, "  Note: {NOTE}")
  # (a token's value keeps its quotes, as the sheets' tokens do)
  expect_identical(o$tokens$NOTE, "\" a\nb \"")
  # and its program is the sheets'
  rs <- tfl_report_code(sp, "T-7", content = "plan")
  ry <- tfl_report_code(tfl_resolve_output(o, st), content = "plan", study = st)
  # (the YAML study has a study_id, so STUDY_ID is a token of its code; the sheets' study rows are never STUDY_*)
  ry <- sub("STUDY_ID = \"U-1\", ", "", ry, fixed = TRUE)
  expect_true(any(grepl("  Indented", rs, fixed = TRUE)))
  expect_identical(ry, rs)
})

# the sheets hold reports only (#1078): the study's look is edited per series
conv_series_files <- function(to) {
  f <- list.files(tflspec:::.study_series_root(to), recursive = TRUE, full.names = TRUE)
  unname(tools::md5sum(f))
}
conv_sheets <- function(from) {
  books <- file.path(from, "spec", c("table_spec.xlsx", "report_spec.xlsx"))
  list(table = tfl_read_table_spec(books),
       planner = tflspec:::.conv_read_planner_sheet(books),
       ard = tflspec:::.conv_read_ard(file.path(from, "spec", "ard_definition.json")),
       listing = tflspec:::.conv_read_lf(file.path(from, "spec", "listing_figure_spec.xlsx")),
       figures = list(`F-1` = yaml::read_yaml(file.path(from, "spec", "figures", "F-1.yml"))),
       study = yaml::read_yaml(file.path(from, "study.yml")))
}

test_that("a convert writes into no series copy", {
  skip_if_not_installed("openxlsx")
  from <- conv_study(withr::local_tempdir())
  to <- withr::local_tempdir()
  copy_series_templates(to, series = "tflspec_v1")
  before <- conv_series_files(to)
  expect_true(length(before) > 0L)
  r <- tfl_convert_sheets_to_yaml(from, to, overwrite = TRUE)
  expect_identical(conv_series_files(to), before)
  expect_false(any(grepl("/spec/series/", normalizePath(r$files, "/"), fixed = TRUE)))
  sh <- conv_sheets(from)
  tfl_yaml_from_sheets(sh, to, overwrite = TRUE)
  expect_identical(conv_series_files(to), before)
  # (a study of two copies and no name: stop; named, it is a name only)
  root <- tflspec:::.study_series_root(to)
  dir.create(file.path(root, "tflspec_v2"))
  file.copy(list.files(file.path(root, "tflspec_v1"), full.names = TRUE), file.path(root, "tflspec_v2"),
            recursive = TRUE)
  expect_error(tfl_yaml_from_sheets(sh, to, overwrite = TRUE), "copies 2 series")
  expect_no_error(tfl_yaml_from_sheets(sh, to, overwrite = TRUE, series = "tflspec_v1"))
  # (every report naming its template: no series is looked for, two copies or not)
  rp <- sh$table$report
  rp[nrow(rp) + 1L, ] <- NA
  rp$output_id[nrow(rp)] <- "F-1"
  rp$type[nrow(rp)] <- "figure"
  # (each kind's page and look, as the report sheet's cell writes them)
  cell <- function(k) {
    if (is.na(k)) return(NA_character_)
    paste(tflspec:::.tpl_name_parts(paste0("tflspec_v1/", tflspec:::.kind_style(k))), collapse = " | ")
  }
  rp$template <- ifelse(is.na(rp$output_id), NA, vapply(rp$type, cell, "", USE.NAMES = FALSE))
  sh$table$report <- rp
  expect_no_error(tfl_yaml_from_sheets(sh, to, overwrite = TRUE))
})

test_that("a row with no output_id on a page or table sheet stops as an old form", {
  skip_if_not_installed("openxlsx")
  from <- conv_study(withr::local_tempdir())
  to <- withr::local_tempdir()
  copy_series_templates(to, series = "tflspec_v1")
  before <- conv_series_files(to)
  msg <- "tfl_series_look_from_sheets\\(.*spec/series/<series>/templates/page_standard[.]yml and style_table[.]yml"
  for (sh in c("header", "footer", "cells", "tables")) {
    s <- conv_sheets(from)
    d <- s$table[[sh]]
    d[nrow(d) + 1L, ] <- NA
    if (sh == "header") { d$line[nrow(d)] <- "1"; d$left[nrow(d)] <- "Acme" }
    if (sh == "footer") { d$line[nrow(d)] <- "1"; d$left[nrow(d)] <- "x" }
    if (sh == "cells") d$template[nrow(d)] <- "{n}"
    if (sh == "tables") d$cols[nrow(d)] <- "TRT"
    s$table[[sh]] <- d
    err <- tryCatch(tfl_yaml_from_sheets(s, to, overwrite = TRUE), error = identity)
    expect_s3_class(err, "tflspec_old_form")
    expect_match(conditionMessage(err), msg, info = sh)
    expect_match(conditionMessage(err), sh, fixed = TRUE, info = sh)
  }
  expect_identical(conv_series_files(to), before)
  # (the report sheet's study row, file and program, is not a look)
  expect_no_error(tfl_yaml_from_sheets(conv_sheets(from), to, overwrite = TRUE))
  # the workbook import stops the same
  d <- to
  tfl_yaml_from_sheets(conv_sheets(from), d, overwrite = TRUE)
  x <- file.path(withr::local_tempdir(), "spec.xlsx")
  tfl_write_spec_xlsx(d, x)
  wb <- openxlsx::loadWorkbook(x)
  hd <- openxlsx::read.xlsx(wb, "header", colNames = TRUE)
  hd[nrow(hd) + 1L, "line"] <- 1
  hd[nrow(hd), "output_id"] <- NA
  openxlsx::writeData(wb, "header", hd, keepNA = FALSE)
  openxlsx::saveWorkbook(wb, x, overwrite = TRUE)
  expect_error(tfl_import_spec_xlsx(d, x), "tfl_series_look_from_sheets", class = "tflspec_old_form")
})

test_that("the sheets from the YAML and the workbook carry no study-wide rows", {
  skip_if_not_installed("openxlsx")
  from <- conv_study(withr::local_tempdir())
  to <- withr::local_tempdir()
  copy_series_templates(to, series = "tflspec_v1")
  tfl_convert_sheets_to_yaml(from, to, overwrite = TRUE)
  back <- tfl_sheets_from_yaml(to)
  look <- c("tables", "variables", "cells", "layout", "columns", "style", "cell_styles", "col_header",
            "page", "header", "footer", "titles", "footnotes")
  for (s in look) {
    d <- back$table[[s]]
    expect_false(any(is.na(d$output_id) | !nzchar(d$output_id)), info = s)
  }
  # (the report sheet's study row holds file and program only)
  r <- back$table$report
  study_row <- r[is.na(r$output_id), , drop = FALSE]
  expect_identical(names(Filter(function(v) any(!is.na(v)), as.list(study_row))), "file")
  x <- file.path(withr::local_tempdir(), "spec.xlsx")
  w <- tfl_write_spec_xlsx(to, x)
  for (s in intersect(c("header", "footer", "titles", "footnotes", "page", "report"), w$sheets)) {
    d <- openxlsx::read.xlsx(x, s)
    expect_false(any(is.na(d$output_id)), info = s)
  }
})

test_that("the tokens sheet's rows with no report are the study's own tokens (study.yml), both ways", {
  skip_if_not_installed("openxlsx")
  from <- conv_study(withr::local_tempdir())
  s <- conv_sheets(from)
  d <- s$table$tokens
  d[nrow(d) + 1L, ] <- NA
  d$name[nrow(d)] <- "STUDY_NOTE"
  d$value[nrow(d)] <- "a study note"
  s$table$tokens <- d
  to <- withr::local_tempdir()
  copy_series_templates(to, series = "tflspec_v1")
  before <- conv_series_files(to)
  # (study.yml is the study's own file, not a series copy: no stop, no copy changed)
  tfl_yaml_from_sheets(s, to, overwrite = TRUE)
  expect_identical(tfl_read_study_spec(to)$study$tokens$STUDY_NOTE, "a study note")
  expect_identical(conv_series_files(to), before)
  back <- tfl_sheets_from_yaml(to)$table$tokens
  expect_identical(back$value[is.na(back$output_id) & back$name %in% "STUDY_NOTE"], "a study note")
  # the workbook carries it and reads it back
  x <- file.path(withr::local_tempdir(), "spec.xlsx")
  tfl_write_spec_xlsx(to, x)
  wb <- openxlsx::read.xlsx(x, "tokens")
  expect_identical(wb$value[is.na(wb$output_id) & wb$name %in% "STUDY_NOTE"], "a study note")
  expect_no_error(suppressMessages(tfl_import_spec_xlsx(to, x)))
  expect_identical(tfl_read_study_spec(to)$study$tokens$STUDY_NOTE, "a study note")
  expect_identical(conv_series_files(to), before)
})

test_that("a study without a report workbook converts: a sheet that is not there has no rows (not NULL)", {
  # the shipped onco example's workbooks have no report sheet in the table
  # workbooks the converter reads (the sheet is NULL there)
  from <- system.file("examples", "onco", "spec", package = "tflspec")
  to <- withr::local_tempdir()
  expect_no_error(suppressMessages(suppressWarnings(
    tfl_convert_sheets_to_yaml(from, to, series = "tflspec_v1"))))
  expect_true(file.exists(file.path(to, "study.yml")))
  # the rule: an absent sheet is a zero-row data frame, so nrow(rows) && ... is a number
  expect_identical(nrow(tflspec:::.conv_scope(NULL, "T-1")), 0L)
  expect_identical(nrow(tflspec:::.conv_scope(data.frame(output_id = "T-2"), "T-1")), 0L)
  expect_identical(nrow(tflspec:::.conv_scope(data.frame(output_id = c("T-1", NA)), "T-1")), 1L)
})

test_that("a report's ai: block, which no sheet holds, stays through the sheets (#1328)", {
  skip_if_not_installed("openxlsx")
  to <- withr::local_tempdir()
  copy_series_templates(to, series = "tflspec_v1")
  suppressWarnings(suppressMessages(tfl_convert_sheets_to_yaml(conv_study(withr::local_tempdir()), to,
                                                               overwrite = TRUE)))
  out <- function(id) file.path(to, "spec", "outputs", paste0(id, ".yml"))
  cat("ai:", "  assumptions:", "  - ARM is the planned arm", "  confirm:", "  - confirm the template",
      file = out("T-1"), sep = "\n", append = TRUE)
  ai <- tfl_read_output(out("T-1"))$ai
  sh <- suppressWarnings(suppressMessages(tfl_sheets_from_yaml(to)))
  # an edited report keeps it; a report that had none gets none
  sh$planner$description[sh$planner$output_id %in% "T-1"] <- "Demographics, edited"
  suppressWarnings(suppressMessages(tfl_yaml_from_sheets(sh, to, overwrite = TRUE)))
  t1 <- tfl_read_output(out("T-1"))
  expect_identical(t1$ai, ai)
  expect_identical(t1$label, "Demographics, edited")
  expect_null(tfl_read_output(out("L-1"))$ai)
  # renamed in the sheets: the new id is a new report (no file to keep from),
  # the old file is left as it was
  ren <- function(x) {
    if (is.data.frame(x) && "output_id" %in% names(x)) x$output_id[x$output_id %in% "T-1"] <- "T-9"
    else if (is.list(x) && !is.data.frame(x)) x[] <- lapply(x, ren)
    x
  }
  before <- readLines(out("T-1"))
  sh2 <- sh
  sh2[c("planner", "table", "ard", "listing")] <- lapply(sh2[c("planner", "table", "ard", "listing")], ren)
  suppressWarnings(suppressMessages(tfl_yaml_from_sheets(sh2, to, overwrite = TRUE)))
  expect_null(tfl_read_output(out("T-9"))$ai)
  expect_identical(readLines(out("T-1")), before)
})

test_that("a rename in the sheets says which kept keys stay behind (SR1321, 10-2-1-5-1)", {
  skip_if_not_installed("openxlsx")
  to <- withr::local_tempdir()
  copy_series_templates(to, series = "tflspec_v1")
  suppressWarnings(suppressMessages(tfl_convert_sheets_to_yaml(conv_study(withr::local_tempdir()), to,
                                                               overwrite = TRUE)))
  out <- function(id) file.path(to, "spec", "outputs", paste0(id, ".yml"))
  cat("ai:", "  confirm:", "  - confirm the template", file = out("T-1"), sep = "\n", append = TRUE)
  sh <- suppressWarnings(suppressMessages(tfl_sheets_from_yaml(to)))
  said <- function(sh) {
    m <- character()
    withCallingHandlers(suppressWarnings(tfl_yaml_from_sheets(sh, to, overwrite = TRUE)),
                        message = function(e) { m <<- c(m, conditionMessage(e)); invokeRestart("muffleMessage") })
    m[grepl("no longer in the sheets", m)]
  }
  # an edit, no rename: nothing said
  sh$planner$description[sh$planner$output_id %in% "T-1"] <- "Demographics, edited"
  expect_length(said(sh), 0L)
  # T-1 renamed T-9: one message naming ai: and both ids
  ren <- function(x) {
    if (is.data.frame(x) && "output_id" %in% names(x)) x$output_id[x$output_id %in% "T-1"] <- "T-9"
    else if (is.list(x) && !is.data.frame(x)) x[] <- lapply(x, ren)
    x
  }
  sh[c("planner", "table", "ard", "listing")] <- lapply(sh[c("planner", "table", "ard", "listing")], ren)
  m <- said(sh)
  expect_length(m, 1L)
  expect_match(m, "T-1 (ai:) is no longer in the sheets", fixed = TRUE)
  expect_match(m, "new in the sheets: T-9", fixed = TRUE)
})
