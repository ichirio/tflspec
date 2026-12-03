# The old forms of the SPEC (R/spec_old_forms.R): one table, one classed
# stop (canon 11-10 :377-:379, 11-12 :380, :433).

test_that("an old form stops with a classed condition that names the form and the place", {
  e <- tryCatch(tflspec:::.old_form_stop("item_fn_map", "T-1.yml"), error = function(e) e)
  expect_s3_class(e, c("tflspec_old_form", "tflspec_spec_form"))
  expect_identical(e$form, "item_fn_map")
  expect_identical(e$where, "T-1.yml")
  expect_match(conditionMessage(e), "^T-1.yml: a content item written as a map .* is no longer read: write it")
  # (a place that knows better says its own text)
  e <- tryCatch(tflspec:::.old_form_stop("titles_at", "S", was = "X", instead = "Y."), error = function(e) e)
  expect_identical(conditionMessage(e), "S: X is no longer read: Y.")
  expect_error(tflspec:::.old_form_stop("nope", "S"), "no old form nope")
})

test_that("the old forms' table: one row a form, each with what to write instead and the canon's line", {
  f <- tflspec:::.old_forms()
  expect_false(anyDuplicated(f$id) > 0L)
  expect_true(all(nzchar(f$was) & nzchar(f$instead) & nzchar(f$canon)))
  expect_true(all(c("spec_version", "patterns_dir", "extends_pattern", "item_fn_map", "titles_at",
                    "footnotes_at", "population", "defaults_page", "series_settings") %in% f$id))
  l <- tflspec:::.old_form_lines()
  expect_length(l, nrow(f) - 1L)
  expect_true(all(startsWith(l, "- ")))
  expect_false(any(grepl("no `spec_version`", l, fixed = TRUE)))
})

test_that("the name closest to a key that is not in a closed list", {
  expect_identical(tflspec:::.near_name("contnet", c("content", "codelists")), "content")
  expect_identical(tflspec:::.near_name("zzz", c("content", "codelists")), NA_character_)
  expect_identical(tflspec:::.near_name("x", character()), NA_character_)
})

test_that("study.yml series_settings: stops in both readers, as an old form of its keys", {
  d <- withr::local_tempdir()
  write_study_yml(d, c("study_id: S-1", "series_settings:", "  demo_v1: {max_rows: 25}"))
  expect_error(tfl_read_study_spec(d), "demo_v1: move these values into", class = "tflspec_spec_keys")
  expect_error(tflspec:::.tr_study(d, "tfl_tpl()"), "demo_v1: move these values into",
               class = "tflspec_spec_keys")
  e <- tryCatch(tflspec:::.tr_study(list(series_settings = list(a_v1 = list())), "tfl_tpl()"),
                error = function(e) e)
  expect_s3_class(e, c("tflspec_spec_keys", "tflspec_spec_form"))
  expect_match(conditionMessage(e), "a_v1: move", fixed = TRUE)
  expect_identical(e$problems$form, "series_settings")
})

test_that("defaults.yml page: of the page's own keys stops as an old form, told from the step's block by its shape", {
  d <- withr::local_tempdir()
  write_study_yml(d, "study_id: S-1")
  dir.create(file.path(d, "spec"))
  f <- file.path(d, "spec", "defaults.yml")
  writeLines(c("page:", "  header:", "    1: {left: X}"), f)
  e <- tryCatch(tfl_read_study_spec(d), error = function(e) e)
  expect_s3_class(e, c("tflspec_spec_keys", "tflspec_spec_form"))
  expect_identical(e$problems$form, "defaults_page")
  expect_match(conditionMessage(e), "page: defaults:", fixed = TRUE)
  # (the page step's block: the study's page, `defaults:`)
  writeLines(c("page:", "  defaults:", "    header:", "      first:", "        '1': {left: X}"), f)
  expect_identical(tfl_read_study_spec(d)$defaults$page$header$first[["1"]]$left, "X")
})

test_that("the old forms of defaults.yml are rows of the table, each with its canon line", {
  f <- tflspec:::.old_forms()
  ids <- c("defaults_styles", "defaults_content", "defaults_data", "defaults_ai", "defaults_analysis",
           "options_name", "options_rounding", "defaults_page", "defaults_styles_data",
           "defaults_page_styles")
  expect_true(all(ids %in% f$id))
  expect_true(all(nzchar(f$instead[f$id %in% ids])))
})

test_that("#11 a content item written as a {fn:, args:, from:} map stops (canon :378)", {
  d <- withr::local_tempdir()
  f <- file.path(d, "T-1.yml")
  writeLines(c("id: T-1", "kind: table", "content:", "  - fn: plan_cells",
               "    args: {categorical: '{n}'}"), f)
  e <- tryCatch(tfl_read_output(f), error = function(e) e)
  expect_s3_class(e, "tflspec_old_form")
  expect_identical(e$form, "item_fn_map")
  expect_match(conditionMessage(e), "T-1.yml: a content item written as a map `{fn: plan_cells",
               fixed = TRUE)
  expect_match(conditionMessage(e), "write it `- plan_cells: {<args>}`", fixed = TRUE)
  # (with `from:` too, and in a layer: the same)
  writeLines(c("id: T-1", "kind: table", "content:", "  - {fn: plan_cells, from: defaults}"), f)
  expect_error(tfl_read_output(f), class = "tflspec_old_form")
  expect_error(tflspec:::.layer_from_list(list(content = list(list(fn = "plan_cells"))), "defaults"),
               class = "tflspec_old_form")
  # the current form reads, and an item made in code is taken as it is
  writeLines(c("id: T-1", "kind: table", "content:", "  - plan_cells: {categorical: '{n}'}"), f)
  expect_identical(tfl_read_output(f)$content[[1]]$fn, "plan_cells")
  o <- tflspec:::.output_from_list(list(id = "T-2", kind = "table",
                                        content = list(tfl_item("plan_cells", list(categorical = "{n}")))))
  expect_identical(o$content[[1]]$args$categorical, "{n}")
  # (a call's value {fn, args} is a nested call, not an item: untouched)
  writeLines(c("id: T-1", "kind: table", "content:",
               "  - plan_style: {border_header: {fn: rtf_border, args: {top: true}}}"), f)
  expect_s3_class(tfl_read_output(f)$content[[1]]$args$border_header, "tfl_call")
})

test_that("#7 a report's keys are a closed list (canon :380); the kept ones read", {
  d <- withr::local_tempdir()
  f <- file.path(d, "T-1.yml")
  rd <- function(...) {
    writeLines(c("id: T-1", ..., "content:", "  - plan_cells: {categorical: '{n}'}"), f)
    tfl_read_output(f)
  }
  # an unknown key stops, naming the closest key, else the keys
  expect_error(rd("kind: table", "lable: A table"),
               "T-1.yml: a key it does not take:\n  - `lable`: not a key: a typo? did you mean `label:`?",
               fixed = TRUE)
  expect_error(rd("kind: table", "zzz: 1"), "a table report takes `id`, `kind`", fixed = TRUE)
  # `settings:` (a report's file) is an old form; `last_step:` takes page only
  e <- tryCatch(rd("kind: table", "settings: {file: x.rtf}"), error = function(e) e)
  expect_s3_class(e, "tflspec_spec_keys")
  expect_identical(e$problems$form, "report_settings")
  expect_error(rd("kind: table", "last_step: ard"), "`last_step`: not built yet", fixed = TRUE)
  # a figure's own parts are a figure's only; `layers:` is an old form
  expect_error(rd("kind: table", "plots: {a: {}}"), "`plots`: a key of a figure report, not of a table one",
               fixed = TRUE)
  expect_error(rd("kind: table", "layers: []"), "a figure's layers are its content's items", fixed = TRUE)
  # the kept keys beside canon :380's list read as they are
  o <- rd("kind: table", "note: why", "style: small_table", "common: {population: SAF}")
  expect_identical(o$note, "why")
  expect_identical(o$style, "small_table")
  writeLines(c("id: F-1", "kind: figure", "note: n", "ggplot2_version: '4.0'",
               "content: [{point: {}}]"), f)
  o <- tfl_read_output(f)
  expect_identical(o$ggplot2_version, "4.0")
  expect_identical(o$content[[1]]$fn, "point")
  # the writer writes the closed list only
  o <- tfl_output("T-2", "table", content = list(tfl_item("plan_cells", list(categorical = "{n}"))))
  o$note <- "kept"
  g <- file.path(d, "T-2.yml")
  tfl_write_output(o, g)
  expect_identical(tfl_read_output(g)$note, "kept")
  o$mystery <- 1
  expect_error(tfl_write_output(o, g), "tfl_write_output(): T-2: a key it does not take:\n  - `mystery`",
               fixed = TRUE)
  o$mystery <- NULL
  o$plots <- list(a = list())
  expect_error(tfl_write_output(o, g), "`plots`: a key of a figure report, not of a table one", fixed = TRUE)
  # the kept keys, beside canon :380's
  expect_true(all(c("note", "ai", "figure", "plots", "compose", "ggplot2_version", "common", "last_step") %in%
                    tflspec:::.output_keys$key))
  expect_false("layers" %in% tflspec:::.output_keys$key)
  expect_setequal(tflspec:::.output_fields,
                  c("id", "kind", "label", "common", "extends", "ard", "data", "codelists", "content", "tokens", "page"))
})

test_that("#7 a report's own settings: file is not read: its TOC entry's, else the study's", {
  s <- tfl_read_study_spec(system.file("extdata", "spec-yaml", package = "tflspec"))
  o <- tfl_read_outputs(system.file("extdata", "spec-yaml", package = "tflspec"))[["T-14-1-1"]]
  base <- tfl_report_path(o, study = s)
  o$settings <- list(file = "other.rtf")
  expect_identical(tfl_report_path(o, study = s), base)
})
