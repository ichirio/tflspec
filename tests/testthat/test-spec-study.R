# The study's YAML files and the layering of a report over its defaults

yml_dir <- function() system.file("extdata", "spec-yaml", package = "tflspec")

test_that("the study spec reads its files; missing ones are empty", {
  s <- tfl_read_study_spec(yml_dir())
  expect_s3_class(s, "tfl_study_spec")
  # (the study's page and default cards are its copy of the series, not defaults.yml)
  expect_null(s$defaults$content)
  expect_null(s$defaults$page)
  expect_identical(s$study$tokens$COMPANY, "Sample Pharma")
  expect_null(s$patterns)
  expect_identical(s$toc, list())
  outs <- tfl_read_outputs(yml_dir())
  expect_identical(names(outs), "T-14-1-1")
})

test_that("an id in two files stops the read", {
  d <- withr::local_tempdir()
  dir.create(file.path(d, "outputs", "sub"), recursive = TRUE)
  writeLines(c("id: T-1", "kind: table", "template: {name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]}"), file.path(d, "outputs", "T-1.yml"))
  writeLines(c("id: T-1", "kind: table", "template: {name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]}"), file.path(d, "outputs", "sub", "again.yml"))
  expect_error(tfl_read_outputs(d), "two files")
})

test_that("study.yml's spec_version: 2 is read; none, an older or a newer one stops", {
  d <- withr::local_tempdir()
  writeLines(c("study_id: V-1", "spec_version: 2"), file.path(d, "study.yml"))
  expect_identical(tfl_read_study_spec(d)$study$spec_version, 2L)
  writeLines(c("study_id: V-1", "spec_version: 99"), file.path(d, "study.yml"))
  expect_error(tfl_read_study_spec(d), "Update tflspec")
  writeLines(c("study_id: V-1", "spec_version: new"), file.path(d, "study.yml"))
  expect_error(tfl_read_study_spec(d), "not a number")
  # an older one, and none: an old form, with the list of every old form
  # and what to write instead (canon 11-10 :377)
  for (x in list(c("study_id: V-1", "spec_version: 1"), "study_id: V-1")) {
    writeLines(x, file.path(d, "study.yml"))
    e <- tryCatch(tfl_read_study_spec(d), error = function(e) e)
    expect_s3_class(e, "tflspec_old_form")
    expect_identical(e$form, "spec_version")
    m <- conditionMessage(e)
    expect_match(m, "write `spec_version: 2` in study.yml", fixed = TRUE)
    for (l in tflspec:::.old_form_lines()) expect_true(grepl(l, m, fixed = TRUE), info = l)
  }
  expect_match(conditionMessage(tryCatch(tfl_read_study_spec(d), error = function(e) e)),
               "a study.yml with no `spec_version`", fixed = TRUE)
  # an empty study.yml says no version either
  writeLines(character(), file.path(d, "study.yml"))
  expect_error(tfl_read_study_spec(d), class = "tflspec_old_form")
  # the other reader of study.yml, the file and the folder
  writeLines("study_id: V-1", file.path(d, "study.yml"))
  rep <- list(id = "T-1", kind = "table", template = list(name = "tflspec_v1/demog"))
  expect_error(tfl_template_resolve(rep, study = d), class = "tflspec_old_form")
  expect_error(tfl_template_resolve(rep, study = file.path(d, "study.yml")), class = "tflspec_old_form")
  # (a list given in code has no file to check)
  expect_identical(tflspec:::.tr_study(list(study_id = "V-1"), "who")$study_id, "V-1")
  # no study.yml: the current form
  file.remove(file.path(d, "study.yml"))
  expect_null(tfl_read_study_spec(d)$study$spec_version)
})

test_that("the writers of study.yml stamp the current spec_version", {
  d <- withr::local_tempdir()
  sample <- system.file("extdata", "spec-yaml", package = "tflspec")
  expect_identical(tfl_read_study_spec(sample)$study$spec_version, tflspec:::.spec_version)
  # an answer's study.yml without the line gets it
  ans <- c("### study.yml", "", "```yaml", "study_id: U-1", "```", "")
  suppressMessages(tfl_ai_unpack(ans, d))
  expect_identical(readLines(file.path(d, "study.yml"))[1L], "spec_version: 2")
  expect_identical(tfl_read_study_spec(d)$study$study_id, "U-1")
  # one with it keeps its own
  ans[4L] <- "spec_version: 2\nstudy_id: U-2"
  suppressMessages(tfl_ai_unpack(ans, d, overwrite = TRUE))
  expect_identical(sum(grepl("^spec_version:", readLines(file.path(d, "study.yml")))), 1L)
  # the AI kit's blank study says it
  expect_true("spec_version: 2" %in% trimws(sub("#.*", "", tflspec:::.ai_blank_spec_md())))
  # a new study's
  skip_if_not_installed("haven")
  s <- file.path(d, "new")
  dir.create(file.path(s, "adam"), recursive = TRUE)
  haven::write_xpt(tflspec:::.ai_chr(tflspec::adsl), file.path(s, "adam", "adsl.xpt"))
  suppressMessages(tfl_ai_study_init(s, adam = "adam", study_id = "N-1"))
  expect_identical(tfl_read_study_spec(s)$study$spec_version, tflspec:::.spec_version)
})

test_that("a report's content as R code (one !r) is read, written and wins whole", {
  d <- withr::local_tempdir()
  dir.create(file.path(d, "outputs"))
  writeLines("codelists: {}", file.path(d, "defaults.yml"))
  copy_series_templates(d, series = "tflspec_v1")
  writeLines(c("id: T-1", "kind: table", "template: {name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]}",
               "data: {source: code, code: !r 'data <- head(adsl)'}",
               "content: !r |", "  plan <- table_plan(data, cols = \"ARM\")"), file.path(d, "outputs", "T-1.yml"))
  o <- tfl_read_outputs(d)[["T-1"]]
  expect_s3_class(o$content, "tfl_r")
  expect_s3_class(o$data$code, "tfl_r")
  expect_output(print(o), "R code")
  r <- tfl_resolve_output(o, tfl_read_study_spec(d))
  expect_s3_class(r$content, "tfl_r")
  f <- withr::local_tempfile(fileext = ".yml")
  tfl_write_output(o, f)
  expect_identical(as.character(tfl_read_output(f)$content), as.character(o$content))
  sh <- tfl_sheets_from_yaml(d)
  rp <- sh$table$report
  expect_match(rp$content_code[rp$output_id %in% "T-1"], "table_plan(data", fixed = TRUE)
  expect_identical(rp$data_code[rp$output_id %in% "T-1"], "data <- head(adsl)")
})

test_that("a YAML report's RTF path: the TOC's file, else the study's, in output_path", {
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "spec", "outputs"), recursive = TRUE)
  write_study_yml(dir, c("study_id: S-1", "settings:", "  output_path: output/tfl",
               "  file: '{output_id}.rtf'"))
  writeLines(c("outputs:", "  - id: T-1", "    kind: table",
               "  - id: T-2", "    kind: table", "    file: t2_{output_id}.rtf"),
             file.path(dir, "spec", "toc.yml"))
  s <- tfl_read_study_spec(dir)
  expect_identical(tfl_report_path(spec_output("table", "T-1"), study = s), "output/tfl/T-1.rtf")
  expect_identical(tfl_report_path(spec_output("table", "T-2"), study = s), "output/tfl/t2_T-2.rtf")
  # no settings: the report's id, no folder
  s$study$settings <- NULL
  expect_identical(tfl_report_path(spec_output("table", "T-1"), study = s), "T-1.rtf")
  expect_error(tfl_report_path(spec_output("table", "T-1")), "study")
})

test_that("a YAML report's RTF path: a file of the report's own, the study's output_path as it is", {
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "spec", "outputs"), recursive = TRUE)
  # (as a study converted from sheets with no default file: each report's
  # own file in the TOC, the study's output_path relative)
  write_study_yml(dir, c("study_id: S-1", "settings:", "  output_path: ../tables"))
  writeLines(c("outputs:", "  - id: T-1", "    kind: table", "    file: t_{output_id}.rtf",
               "  - id: T-2", "    kind: table"), file.path(dir, "spec", "toc.yml"))
  s <- tfl_read_study_spec(dir)
  expect_identical(tfl_report_path(spec_output("table", "T-1"), study = s), "../tables/t_T-1.rtf")
  expect_identical(tfl_report_path(spec_output("table", "T-2"), study = s), "../tables/T-2.rtf")
  # (a report's own settings: file is an old form, not read: canon 11-12 :380)
  o <- spec_output("table", "T-2")
  o$settings <- list(file = "own_{output_id}.rtf")
  expect_identical(tfl_report_path(o, study = s), "../tables/T-2.rtf")
})

test_that("the defaults' content is a table's: a figure or a listing takes their page, not it", {
  s <- tfl_read_study_spec(yml_dir())
  for (kind in c("figure", "listing")) {
    o <- spec_output(kind, "X-1", content = list(tfl_item("plan_listing", list())))
    r <- tfl_resolve_output(o, s)
    # (none of the defaults'; a listing with no page size is given its 22 rows, #638;
    # a figure is given nothing)
    expect_identical(vapply(r$content, `[[`, "", "fn"),
                     if (kind == "listing") c("plan_listing", "plan_paginate_rows") else "plan_listing",
                     info = kind)
    # the page still comes from the defaults
    expect_identical(r$page$header[["1"]]$right, "{STATUS}", info = kind)
  }
  # a table keeps them
  o <- spec_output("table", "X-1", content = list(tfl_item("table_plan", list())))
  expect_gt(length(tfl_resolve_output(o, s)$content), 1L)
})

test_that("page: rtf_tables' font size (an earlier converter's) is the plan's on resolve", {
  s <- tfl_read_study_spec(yml_dir())
  o <- spec_output("table", "T-5", content = list(tfl_item("table_plan", list(cols = "TRT"))),
                  page = list(rtf_tables = list(font_size_half_points = 16L, auto_title = TRUE)))
  r <- tfl_resolve_output(o, s)
  sty <- Filter(function(it) identical(it$fn, "plan_style"), r$content)
  expect_identical(sty[[1L]]$args$font_size_half_points, 16L)
  expect_null(r$page$rtf_tables$font_size_half_points)
  expect_true(isTRUE(r$page$rtf_tables$auto_title))
  # the report's own plan_style key wins
  o$content <- c(o$content, list(tfl_item("plan_style", list(font_size_half_points = 18L))))
  r <- tfl_resolve_output(o, s)
  sty <- Filter(function(it) identical(it$fn, "plan_style"), r$content)
  expect_identical(sty[[1L]]$args$font_size_half_points, 18L)
})
