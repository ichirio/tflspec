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
  code <- body(tflspec:::.series_part("methods"))
  expect_true(any(grepl("my_summary(", code, fixed = TRUE)))
})

test_that("SR0201 a report written as its own code names its kind's page and look styles", {
  d <- rs_chain_study()
  copy_series_templates(d, series = "tflspec_v1")
  s <- tfl_read_study_spec(d)
  # the styles of tflspec_v1 by kind: a table and a figure a page and a look,
  # a listing the page only
  want <- list(table = c("tflspec_v1/standard_letter", "tflspec_v1/standard_table_style"),
               listing = "tflspec_v1/standard_letter",
               figure = c("tflspec_v1/standard_letter", "tflspec_v1/standard_figure_style"))
  for (k in names(want)) {
    expect_identical(tflspec:::.tpl_name_parts(paste0("tflspec_v1/", tflspec:::.kind_style(k))),
                     want[[k]], info = k)
    # (each a definition of the series: the list reads as the report's template)
    f <- file.path(d, "spec", "outputs", "C-1.yml")
    writeLines(c("id: C-1", paste0("kind: ", k), "label: Code only",
                 sprintf("template: {name: [%s]}", paste(want[[k]], collapse = ", "))), f)
    o <- tfl_read_output(f)
    expect_identical(o$template$name, paste0("tflspec_v1/", tflspec:::.kind_style(k)), info = k)
    expect_true(is.list(tflspec:::.tpl_def(o$template$name, d)), info = k)
    # a report with no template is told this list for its kind
    writeLines(c("id: C-1", paste0("kind: ", k), "label: Code only"), f)
    e <- tryCatch(tfl_read_output(f), error = function(e) e)
    expect_s3_class(e, "tflspec_no_template")
    shown <- paste(sub("^tflspec_v1/", "<series>/", want[[k]]), collapse = ", ")
    if (length(want[[k]]) > 1L) shown <- paste0("[", shown, "]")
    expect_match(conditionMessage(e), paste0("`", shown, "`"), fixed = TRUE, info = k)
  }
})

test_that("SR0218 tfl_template_to_spec() names the style its template's chain folds on, the pair joined by +", {
  d <- rs_chain_study()
  copy_series_templates(d, series = "tflspec_v1")
  f <- file.path(d, "spec", "outputs", "T-S.yml")
  writeLines(c("id: T-S", "kind: table", "label: A summary",
               "template:", "  name: tflspec_v1/tflspec_summary", "  population: SAF", "  by: TRT01A",
               "  continuous: [AGE]", "  categorical: [SEX]"), f)
  b <- tfl_template_to_spec(tfl_read_output(f), tfl_read_study_spec(d))
  # (the layout extends [standard_letter, standard_table_style])
  expect_identical(b$template, list(name = "tflspec_v1/standard_letter+standard_table_style"))
  # written back, the name is the list of the two
  g <- withr::local_tempfile(fileext = ".yml")
  tfl_write_output(b, g)
  expect_true(any(grepl("[tflspec_v1/standard_letter, tflspec_v1/standard_table_style]",
                        readLines(g, encoding = "UTF-8"), fixed = TRUE)))
  # the chain's style for a figure layout and a listing layout, by the same rule
  expect_identical(attr(tflspec:::.tpl_def("tflspec_v1/km_1", d), "style"),
                   "standard_letter+standard_figure_style")
  expect_identical(attr(tflspec:::.tpl_def("tflspec_v1/tflspec_listing", d), "style"), "small_letter")
})

test_that("SR0868 a report SPEC removes a template's analysis row with `!unset {id: x}`", {
  d <- rs_chain_study()
  s <- tfl_read_study_spec(d)
  f <- rs_report(d, "T-1", c("template:", "  name: tflspec_chain/base", "  by: TRT01A",
                             "analysis:", "  - !unset {id: CAT}"))
  o <- tfl_read_output(f)
  ids <- function(o) vapply(o$ard$analyses, function(a) as.character(a$id), "")
  expect_identical(ids(tfl_resolve_output(o, s)), "BIGN")
  # written and read back: the row still removes CAT
  g <- withr::local_tempfile(fileext = ".yml")
  tfl_write_output(o, g)
  expect_identical(ids(tfl_resolve_output(tfl_read_output(g), s)), "BIGN")
  # tfl_check_spec() takes the row as a removal, not as an analysis that is no map
  p <- suppressWarnings(suppressMessages(tfl_check_spec(s, adam = FALSE)))
  expect_false(any(grepl("is not a map", p$message, fixed = TRUE)))
  # and the objects of the report have no CAT
  expect_false("CAT" %in% tfl_output_objects(o, s)$item_id)
  # an `!unset` with no id is no row: it still stops
  f <- rs_report(d, "T-1", c("template:", "  name: tflspec_chain/base", "  by: TRT01A",
                             "analysis:", "  - !unset"))
  expect_error(tfl_read_output(f), "is the list of the report's analyses", fixed = TRUE)
})

test_that("SR0185 tfl_check_spec(): a report file of spec/outputs whose name is not its id is an error row", {
  d <- rs_chain_study()
  rs_report(d, "T-1", c("template:", "  name: tflspec_chain/base", "  by: TRT01A"))
  f <- file.path(d, "spec", "outputs", "T-2.yml")
  writeLines(c("id: T-X", "kind: table", "label: A table",
               "template:", "  name: tflspec_chain/base", "  by: TRT01A"), f)
  # (the file still reads: the check is where it shows)
  expect_identical(tfl_read_output(f)$id, "T-X")
  expect_length(tfl_read_outputs(d), 2L)
  p <- suppressWarnings(suppressMessages(tfl_check_spec(d, adam = FALSE)))
  r <- p[p$part == "file" & p$item == "T-2.yml", , drop = FALSE]
  expect_identical(nrow(r), 1L)
  expect_identical(r$level, "error")
  expect_identical(r$output_id, "T-X")
  expect_match(r$message, "the file is T-2.yml and its `id:` is T-X", fixed = TRUE)
  # the file named by its id: no row
  expect_false(any(p$part == "file" & p$item == "T-1.yml"))
})

test_that("SR0238 tfl_check_spec(): a report with no label is an error row", {
  d <- rs_chain_study()
  rs_report(d, "T-1", c("template:", "  name: tflspec_chain/base", "  by: TRT01A"))
  f <- file.path(d, "spec", "outputs", "T-2.yml")
  writeLines(c("id: T-2", "kind: table", "template:", "  name: tflspec_chain/base", "  by: TRT01A"), f)
  # (it still reads)
  expect_true(is.na(tfl_read_output(f)$label %||% NA))
  p <- suppressWarnings(suppressMessages(tfl_check_spec(d, adam = FALSE)))
  r <- p[p$item == "label" & p$part == "report", , drop = FALSE]
  expect_identical(r$output_id, "T-2")
  expect_identical(r$level, "error")
  expect_match(r$message, "has no `label:`", fixed = TRUE)
  # an empty label is none either
  writeLines(c("id: T-2", "kind: table", "label: ''", "template:", "  name: tflspec_chain/base",
               "  by: TRT01A"), f)
  p <- suppressWarnings(suppressMessages(tfl_check_spec(d, adam = FALSE)))
  expect_identical(p$output_id[p$item == "label" & p$part == "report"], "T-2")
})
