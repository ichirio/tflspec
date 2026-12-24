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

# ---- every old form, raised where it is read ---------------------------------

# the forms a condition names: its own (tflspec_old_form) or its rows'
# (tflspec_spec_keys)
of_forms <- function(e) unique(c(e$form, if (is.data.frame(e$problems)) e$problems$form))
caught <- function(expr) tryCatch({ force(expr); NULL }, error = function(e) e)
# a study whose study.yml has `study` (lines), and its spec/defaults.yml and
# spec/options.yml when given; `more(d)` adds what else it needs
of_study <- function(study = character(), defaults = NULL, options = NULL, more = NULL) {
  d <- withr::local_tempdir()
  write_study_yml(d, c("study_id: S-1", study))
  dir.create(file.path(d, "spec"))
  if (!is.null(defaults)) writeLines(defaults, file.path(d, "spec", "defaults.yml"))
  if (!is.null(options)) writeLines(options, file.path(d, "spec", "options.yml"))
  if (!is.null(more)) more(d)
  caught(tfl_read_study_spec(d))
}
# a report file of these lines, read
of_report <- function(...) {
  f <- file.path(withr::local_tempdir(), "T-1.yml")
  writeLines(c("id: T-1", ...), f)
  caught(tfl_read_output(f))
}
on_tpl <- c("kind: table", "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}")
on_fig <- c("kind: figure", "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_figure]}")
# a report of a figure template of the sample study with these arguments, resolved
of_axis <- function(name, ...) {
  d <- withr::local_tempdir()
  bds_study(d)
  f <- file.path(d, "spec", "outputs", "F-AX.yml")
  writeLines(c("id: F-AX", "kind: figure", "label: x", "template:", paste0("  name: tflspec_v1/", name),
               "  population: SAF", "  from: ADTTE", "  param: OS", "  by: TRT01A", paste0("  ", c(...))), f)
  st <- tfl_read_study_spec(d)
  caught(tfl_resolve_output(tfl_read_output(f), st))
}
# a definition of the study's copy of tflspec_v1 with these lines, read
of_def <- function(...) {
  d <- withr::local_tempdir()
  copy_series_templates(d, templates = c("tflspec_v1/page_standard", "tflspec_v1/style_table"))
  writeLines(c("name: bad", "extends: [page_standard, style_table]", ...),
             file.path(d, "spec", "series", "tflspec_v1", "templates", "bad.yml"))
  caught(tflspec:::.tpl_def("tflspec_v1/bad", d))
}
# the sheets of the fixture study, changed by `edit`, back to YAML in a
# study with its copy of the series
of_sheets <- function(edit) {
  src <- system.file("extdata", "spec-yaml", package = "tflspec")
  sh <- edit(suppressWarnings(suppressMessages(tfl_sheets_from_yaml(src))))
  to <- withr::local_tempdir()
  dir.create(file.path(to, "spec"))
  file.copy(file.path(src, "series"), file.path(to, "spec"), recursive = TRUE)
  caught(suppressWarnings(suppressMessages(tfl_yaml_from_sheets(sh, to))))
}

# one trigger a form: the table's ids and these are the same list
old_form_triggers <- list(
  spec_version = function() of_study("spec_version: 1"),
  patterns_dir = function() of_study(more = function(d) {
    dir.create(file.path(d, "spec", "patterns"))
    writeLines("content: []", file.path(d, "spec", "patterns", "pp.yml"))
  }),
  sheet_pattern = function() of_sheets(function(sh) {
    sh$table$report$pattern[sh$table$report$output_id %in% "T-14-1-1"] <- "@house"
    sh
  }),
  sheet_style_rows = function() of_sheets(function(sh) {
    h <- sh$table$header
    h[nrow(h) + 1L, "output_id"] <- "@house"
    h$line[nrow(h)] <- "1"
    h$left[nrow(h)] <- "X"
    sh$table$header <- h
    sh
  }),
  sheet_study_rows = function() of_sheets(function(sh) {
    h <- sh$table$header
    h[nrow(h) + 1L, "output_id"] <- NA
    h$line[nrow(h)] <- "1"
    h$left[nrow(h)] <- "X"
    sh$table$header <- h
    sh
  }),
  item_fn_map = function() of_report(on_tpl, "content:", "  - fn: plan_cells", "    args: {categorical: '{n}'}"),
  fig_tfl_image = function() of_report(on_fig, "content:", "  - ggplot: {}", "  - tfl_image: {dpi: 300}"),
  titles_at = function() of_study(c("settings:", "  titles_at: header")),
  footnotes_at = function() of_study(c("settings:", "  footnotes_at: footer")),
  population = function() of_report("kind: table", "population: SAF"),
  listing_data_map = function() of_report("kind: listing", "template: {name: tflspec_v1/page_standard}",
                                          "data: {source: dataset, dataset: ADAE, sort: [USUBJID]}",
                                          "content: []"),
  figure_data_map = function() of_report(on_fig, "data:", "  source: code",
                                         "  steps: [{step: read, dataset: ADTTE}]", "content: []"),
  analysis_map = function() of_report(on_tpl, "analysis:", "  analyses:",
                                      "    - {id: AGE, method: continuous, data: adsl_sub, variables: [AGE]}"),
  defaults_page = function() of_study(defaults = c("page:", "  header: {}")),
  report_page_tokens = function() of_report(on_tpl, "page:", "  tokens: {A: b}"),
  page_rtf_default_format = function() of_report(on_tpl, "page:", "  rtf_default_format: {font_size_half_points: 16}"),
  defaults_styles = function() of_study(defaults = "styles: {}"),
  defaults_content = function() of_study(defaults = "content: {}"),
  defaults_data = function() of_study(defaults = "data: {}"),
  defaults_ai = function() of_study(defaults = "ai: {}"),
  defaults_analysis = function() of_study(defaults = "analysis: {}"),
  defaults_options = function() of_study(defaults = "options: {}"),
  defaults_ard_statistics = function() of_study(defaults = c("ard_statistics:", "  n: N")),
  options_name = function() of_study(options = c("options:", "  foo.bar: 1")),
  defaults_force = function() of_study(defaults = "force: {}"),
  options_rounding = function() of_study(options = c("options:", "  rtfreporter.rounding: sas")),
  series_settings = function() of_study(c("series_settings:", "  a_v1: {}")),
  contents = function() of_report("kind: table", "contents: {}"),
  ard_key = function() of_report("kind: table", "ard: {}"),
  template_ard = function() of_report("kind: table", "template: {name: demog, ard: {}}"),
  report_settings = function() of_report("kind: table", "settings: {file: x.rtf}"),
  study_series = function() of_study("series: tflspec_v1"),
  settings_shell_code = function() of_study(c("settings:", "  shell_code: x")),
  ai_ask_when = function() of_study(c("ai:", "  ask_when: x")),
  ai_footnotes_at = function() of_study(c("ai:", "  footnotes_at: x")),
  ai_titles_in_header = function() of_study(c("ai:", "  titles_in_header: true")),
  report_layers = function() of_report("kind: figure", "layers: []"),
  fig_design_keys = function() of_report(on_fig, "plot: {theme: bw}"),
  fig_design = function() caught(tfl_content_code(tfl_output(
    "F-1", "figure", template = list(name = "tflspec_v1/page_standard+style_figure"),
    content = list(tfl_item("km_curve", list()))))),
  report_outputs = function() of_report("kind: table", "base: {}"),
  ard_study_rounding = function() of_study(c("keys:", "  rounding: sas")),
  ard_study_output = function() of_study(c("keys:", "  output: x")),
  header_n_column = function() caught(tflspec:::.ard_spec_sheet(
    data.frame(output_id = "T-1", header_n = "x", stringsAsFactors = FALSE), "tables")),
  settings_rounding = function() of_study(c("settings:", "  rounding: sas")),
  template_defaults = function() of_def("defaults: {}"),
  template_template = function() of_def("template: bad"),
  template_kind = function() of_def("kind: table"),
  template_style = function() of_def("style: standard_table"),
  # (the sheets' study row `style`, the default page rows' set; study.yml's
  # `settings: style` stops in its own test below, with and without the folder)
  settings_style = function() of_sheets(function(sh) {
    st <- sh$table$study %||% data.frame(key = character(), value = character(), stringsAsFactors = FALSE)
    st[nrow(st) + 1L, "key"] <- "style"
    st$value[nrow(st)] <- "house"
    sh$table$study <- st
    sh
  }),
  report_extends = function() of_report("kind: table", "extends: [defaults]"),
  report_style = function() of_report("kind: table", "style: small_table"),
  report_last_step = function() of_report("kind: table", "last_step: page"),
  report_common = function() of_report("kind: table", "common: {population: SAF}"),
  template_style_name = function() of_report("kind: table", "template: {name: demog, style: tfl_small}"),
  template_args = function() of_report("kind: table", "template: {name: demog, args: {by: TRT01A}}"),
  template_steps = function() of_report("kind: table", "template: {name: demog, analysis: {x: 1}}"),
  template_preset = function() of_report("kind: figure", "template: km_simple"),
  figure_key = function() of_report(on_fig, "figure: {name: km_curves, args: {by: TRT01A}}"),
  old_style_name = function() caught(tflspec:::.template_file("tflspec_v1/tfl_small")),
  # (an old name of the bundled series, from the map: R/spec_old_forms.R)
  old_template_name = function() of_report("kind: table", paste0(
    "template: {name: tflspec_v1/", names(tflspec:::.tpl_renamed)[[1L]], "}")),
  template_axis_args = function() of_axis("f_km", "x_min: 3"),
  series_styles = function() {
    d <- withr::local_tempdir()
    dir.create(file.path(d, "x_v1"))
    writeLines(c("name: x_v1", "styles: {}"), file.path(d, "x_v1", "series.yml"))
    caught(tfl_series_read("x_v1", d))
  })

test_that("every old form of the table has its one trigger here, and no trigger is of no form", {
  expect_setequal(names(old_form_triggers), tflspec:::.old_forms()$id)
})

test_that("each old form stops where it is read, naming its form (or saying its line)", {
  skip_on_cran()
  f <- tflspec:::.old_forms()
  for (id in names(old_form_triggers)) {
    e <- old_form_triggers[[id]]()
    expect_true(inherits(e, "error"), info = id)
    if (!inherits(e, "error")) next
    # (a sheet's column says the form's line: no condition of its own)
    said <- id %in% of_forms(e) ||
      grepl(f$instead[f$id == id], conditionMessage(e), fixed = TRUE)
    expect_true(said, info = paste(id, ":", conditionMessage(e)))
  }
})

test_that("defaults.yml page: stops as an old form, whatever it holds: the page is the copied series'", {
  for (lines in list(c("page:", "  header:", "    1: {left: X}"),
                     c("page:", "  defaults:", "    header:", "      first:", "        '1': {left: X}"))) {
    e <- of_study(defaults = lines)
    expect_s3_class(e, c("tflspec_spec_keys", "tflspec_spec_form"))
    expect_identical(e$problems$form, "defaults_page")
    expect_match(conditionMessage(e), "page_standard.yml", fixed = TRUE)
  }
})

test_that("#11 a content item written as a {fn:, args:, from:} map stops (canon :378)", {
  d <- withr::local_tempdir()
  f <- file.path(d, "T-1.yml")
  writeLines(c("id: T-1", on_tpl, "content:", "  - fn: plan_cells",
               "    args: {categorical: '{n}'}"), f)
  e <- tryCatch(tfl_read_output(f), error = function(e) e)
  expect_s3_class(e, "tflspec_old_form")
  expect_identical(e$form, "item_fn_map")
  expect_match(conditionMessage(e), "T-1.yml: a content item written as a map `{fn: plan_cells",
               fixed = TRUE)
  expect_match(conditionMessage(e), "write it `- plan_cells: {<args>}`", fixed = TRUE)
  # (with `from:` too, and in a layer: the same)
  writeLines(c("id: T-1", on_tpl, "content:", "  - {fn: plan_cells, from: defaults}"), f)
  expect_error(tfl_read_output(f), class = "tflspec_old_form")
  # the current form reads, and an item made in code is taken as it is
  writeLines(c("id: T-1", on_tpl, "content:", "  - plan_cells: {categorical: '{n}'}"), f)
  expect_identical(tfl_read_output(f)$content[[1]]$fn, "plan_cells")
  o <- tflspec:::.output_from_list(list(id = "T-2", kind = "table",
                                        template = list(name = "tflspec_v1/page_standard+style_table"),
                                        content = list(tfl_item("plan_cells", list(categorical = "{n}")))))
  expect_identical(o$content[[1]]$args$categorical, "{n}")
  # (a call's value {fn, args} is a nested call, not an item: untouched)
  writeLines(c("id: T-1", on_tpl, "content:",
               "  - plan_style: {border_header: {fn: rtf_border, args: {top: true}}}"), f)
  expect_s3_class(tfl_read_output(f)$content[[1]]$args$border_header, "tfl_call")
})

test_that("a figure's content item tfl_image stops: it is rtfplot, by rtfplot()'s names (#1033 P3)", {
  d <- withr::local_tempdir()
  f <- file.path(d, "F-1.yml")
  writeLines(c("id: F-1", on_fig, "content:", "  - ggplot: {}",
               "  - tfl_image: {width_in: fit, height_in: 4, dpi: 150, file: '{output_id}.png'}"), f)
  e <- tryCatch(tfl_read_output(f), error = function(e) e)
  expect_s3_class(e, "tflspec_old_form")
  expect_identical(e$form, "fig_tfl_image")
  expect_match(conditionMessage(e), "F-1.yml: a figure's content item `tfl_image` is no longer read",
               fixed = TRUE)
  expect_match(conditionMessage(e),
               "write it `- rtfplot: {render_width: fit, render_height: 4, render_dpi: 150, file: '{output_id}.png'}`",
               fixed = TRUE)
  # (with `when:` beside it, and one made in code: the same stop)
  writeLines(c("id: F-1", on_fig, "content:", "  - ggplot: {}", "  - tfl_image: {}", "    when: 'TRUE'"), f)
  expect_error(tfl_read_output(f), class = "tflspec_old_form")
  e <- tryCatch(tflspec:::.fig_split_content(list(tfl_item("ggplot", list()), tfl_item("tfl_image", list()))),
                error = function(e) e)
  expect_identical(e$form, "fig_tfl_image")
  expect_match(conditionMessage(e), "write it `- rtfplot: {}`", fixed = TRUE)
  # the new form reads
  writeLines(c("id: F-1", on_fig, "content:", "  - ggplot: {}", "  - rtfplot: {render_dpi: 300}"), f)
  expect_equal(tfl_read_output(f)$content[[2]]$args$render_dpi, 300)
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
  expect_error(rd("kind: table", "zzz: 1"), "a table report takes `spec_version`, `id`, `kind`", fixed = TRUE)
  # `settings:` (a report's file) is an old form, as are `extends:`, `style:`
  # and `last_step:` (a report names its template and is made to its page)
  ks <- c(report_settings = "settings: {file: x.rtf}", report_extends = "extends: [defaults]",
          report_style = "style: small_table", report_last_step = "last_step: page")
  for (form in names(ks)) {
    e <- tryCatch(rd("kind: table", ks[[form]]), error = function(e) e)
    expect_s3_class(e, "tflspec_spec_keys")
    expect_true(form %in% e$problems$form, info = form)
  }
  # a figure's own parts are a figure's only; `layers:` is an old form
  expect_error(rd("kind: table", "ggplot2_version: '4.0'"),
               "`ggplot2_version`: a key of a figure report, not of a table one", fixed = TRUE)
  expect_error(rd("kind: table", "layers: []"), "a figure's content is cards", fixed = TRUE)
  # the kept keys beside canon :380's list read as they are
  o <- rd(on_tpl, "note: why")
  expect_identical(o$note, "why")
  writeLines(c("id: F-1", "kind: figure", "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_figure]}", "note: n",
               "ggplot2_version: '4.0'", "content: [{ggplot: {}}]"), f)
  o <- tfl_read_output(f)
  expect_identical(o$ggplot2_version, "4.0")
  expect_identical(o$content[[1]]$fn, "ggplot")
  # the writer writes the closed list only
  o <- tfl_output("T-2", "table", content = list(tfl_item("plan_cells", list(categorical = "{n}"))),
                  template = list(name = "tflspec_v1/page_standard+style_table"))
  o$note <- "kept"
  g <- file.path(d, "T-2.yml")
  tfl_write_output(o, g)
  expect_identical(tfl_read_output(g)$note, "kept")
  o$mystery <- 1
  expect_error(tfl_write_output(o, g), "tfl_write_output(): T-2: a key it does not take:\n  - `mystery`",
               fixed = TRUE)
  o$mystery <- NULL
  o$ggplot2_version <- "4.0"
  expect_error(tfl_write_output(o, g), "`ggplot2_version`: a key of a figure report, not of a table one",
               fixed = TRUE)
  # the kept keys, beside canon :380's
  expect_true(all(c("note", "ai", "ggplot2_version", "template") %in% tflspec:::.output_keys$key))
  expect_false(any(c("layers", "plot", "plots", "compose", "figure", "extends", "style", "last_step", "common") %in%
                     tflspec:::.output_keys$key))
  expect_setequal(tflspec:::.output_fields,
                  c("id", "kind", "label", "ard", "data", "codelists", "content", "tokens", "page"))
})

test_that("#7 a report's own settings: file is not read: its TOC entry's, else the study's", {
  s <- tfl_read_study_spec(system.file("extdata", "spec-yaml", package = "tflspec"))
  o <- tfl_read_outputs(system.file("extdata", "spec-yaml", package = "tflspec"))[["T-14-1-1"]]
  base <- tfl_report_path(o, study = s)
  o$settings <- list(file = "other.rtf")
  expect_identical(tfl_report_path(o, study = s), base)
})

test_that("tfl_output() stops on an old report key with its old form, and names any other argument", {
  tp <- list(name = "tflspec_v1/page_standard+style_table")
  expect_error(tfl_output("T-1", "table", template = tp, extends = "x"),
               "`extends:` .*is no longer read|report's `extends:`")
  e <- tryCatch(tfl_output("T-1", "table", template = tp, style = "tfl_small"), error = function(e) e)
  expect_s3_class(e, "tflspec_old_form")
  expect_identical(e$form, "report_style")
  expect_error(tfl_output("T-1", "table", template = tp, last_step = "page"), "last_step")
  expect_error(tfl_output("T-1", "table", template = tp, nope = 1), "no argument `nope`")
  # the positional order is kept: a new argument (`study`) only after `tokens`
  expect_identical(utils::tail(names(formals(tfl_output)), 3L), c("tokens", "study", "..."))
})

test_that("a figure whose template is a design preset in the map form stops with the template_preset line", {
  pre <- tfl_fig_templates()$template[1L]
  o <- list(id = "F-1", kind = "figure", template = list(name = pre))
  skip_if(!tflspec:::.fig_preset_named(o$template))
  e <- tryCatch(tflspec:::.report_no_template_stop(o, "x"), error = function(e) e)
  expect_s3_class(e, "tflspec_old_form")
  expect_identical(e$form, "template_preset")
  expect_match(conditionMessage(e), pre, fixed = TRUE)
  # a map with no preset still says it names no template
  e <- tryCatch(tflspec:::.report_no_template_stop(list(id = "F-1", kind = "figure"), "x"),
                error = function(e) e)
  expect_s3_class(e, "tflspec_no_template")
})

test_that("two rows with one id in one definition stop at read", {
  f <- tempfile("dup", fileext = ".yml")
  on.exit(unlink(f), add = TRUE)
  writeLines(c("name: dup", "analysis:", "  - {id: A, method: x}", "  - {id: A, method: y}"), f)
  expect_error(tflspec:::.tpl_def_read(f, tflspec:::.series_handlers()), "two analysis rows have id `A`")
  writeLines(c("name: dup", "data:", "  - {id: d, from: adsl}", "  - {id: d, from: adae}"), f)
  expect_error(tflspec:::.tpl_def_read(f, tflspec:::.series_handlers()), "two data rows have id `d`")
  writeLines(c("name: dup", "groups:", "  - {id: g}", "  - {id: g}"), f)
  expect_error(tflspec:::.tpl_def_read(f, tflspec:::.series_handlers()), "two groups rows have id `g`")
  # one row of an id, and an `!unset` of it beside, are no duplicate
  writeLines(c("name: dup", "data:", "  - {id: d, from: adsl}", "  - !unset {id: e}"), f)
  expect_silent(tflspec:::.tpl_def_read(f, tflspec:::.series_handlers()))
  g <- file.path(tempdir(), "T-DUP.yml")
  on.exit(unlink(g), add = TRUE)
  writeLines(c("id: T-DUP", "kind: table", "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}",
               "data:", "  - {id: d, from: adsl}", "  - {id: d, from: adae}"), g)
  expect_error(tfl_read_output(g), "T-DUP.yml: two data rows have id `d`")
})

test_that("study.yml `settings: style` stops as an old form, the study folder known or not (canon 12-06)", {
  # (no template declares it as a setting)
  expect_false("style" %in% tflspec:::.settings_declared())
  for (e in list(of_study(c("settings:", "  style: tfl_small")),
                 caught(tflspec:::.study_yml_form_check(list(settings = list(style = "tfl_small")))))) {
    expect_s3_class(e, "tflspec_spec_keys")
    expect_true("settings_style" %in% e$problems$form)
    expect_match(conditionMessage(e), "no longer read", fixed = TRUE)
  }
  # (the folder known: the keys of a study folder that exists)
  d <- withr::local_tempdir()
  write_study_yml(d, "study_id: S-1")
  p <- tflspec:::.study_yml_key_problems(list(settings = list(style = "x")), dir = d)
  expect_true("settings_style" %in% p$form)
})

test_that("spec 9-3 (SR0021): a report whose only old part is a report-level common: stops, it is not read", {
  tpl <- c("id: T-1", "kind: table", "template: {name: tflspec_v1/t_summary}",
           "common: {population: SAF}")
  code <- c("id: T-2", "kind: table",
            "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}",
            "common: {population: SAF}",
            "data:", "  - {id: adsl_sub, from: ADSL}",
            "content:", "  - table_plan: {cols: TRT01A}")
  for (lines in list(tpl, code)) {
    f <- withr::local_tempfile(fileext = ".yml")
    writeLines(lines, f)
    e <- expect_error(tfl_read_output(f), class = "tflspec_spec_form")
    expect_s3_class(e, "tflspec_spec_keys")
    expect_identical(e$problems$form, "report_common")
    expect_match(conditionMessage(e), "common", fixed = TRUE)
    expect_match(conditionMessage(e), "OUTPUT_POPULATION", fixed = TRUE)
  }
  e2 <- expect_error(tfl_output(id = "T-1", kind = "table", common = list(population = "SAF"),
                                template = list(name = "tflspec_v1/page_standard+style_table")),
                     class = "tflspec_old_form")
  expect_match(conditionMessage(e2), "common", fixed = TRUE)
  expect_match(conditionMessage(e2), "OUTPUT_POPULATION", fixed = TRUE)
})

test_that("SR1259 SR1243 SR1244: an axis argument that is gone stops, naming it and what to do", {
  skip_on_cran()
  for (n in c("f_km", "f_km_fn")) {
    e <- of_axis(n, "x_min: 3")
    expect_true("template_axis_args" %in% of_forms(e), info = n)
    m <- conditionMessage(e)
    expect_match(m, "`x_min`", fixed = TRUE)
    expect_match(m, "the time axis starts at 0; take the line out", fixed = TRUE)
    expect_false(grepl("did you mean", m, fixed = TRUE))
  }
  for (n in c("f_trend", "f_box")) {
    e <- of_axis(n, "x_min: 1.5", "x_max: 2.5")
    expect_true("template_axis_args" %in% of_forms(e), info = n)
    m <- conditionMessage(e)
    expect_match(m, "`x_min`, `x_max`", fixed = TRUE)
    expect_match(m, "the counts under the figure do not follow a cut axis", fixed = TRUE)
    expect_match(m, "choose the visits shown with `where`, and take the lines out", fixed = TRUE)
  }
  # f_km keeps its x_max
  expect_null(of_axis("f_km", "x_max: 24"))
})

test_that("figure: is an old form of a report and of a template: the function is a content card", {
  e <- of_report(on_fig, "figure: km_curves")
  expect_true("figure_key" %in% of_forms(e))
  expect_match(conditionMessage(e), "write the function as the one card of `content:`", fixed = TRUE)
  expect_true("figure_key" %in% of_forms(of_def("figure: km_curves")))
  # tfl_check_spec(): one error row for the key, the report's others read
  d <- withr::local_tempdir()
  file.copy(system.file("extdata", "spec-yaml", package = "tflspec"), d, recursive = TRUE)
  d <- file.path(d, "spec-yaml")
  writeLines(c("id: F-9", on_fig, "label: Old key", "figure: {name: km_curves, args: {by: TRT01A}}"),
             file.path(d, "outputs", "F-9.yml"))
  r <- tfl_check_spec(d, adam = FALSE)
  r <- r[r$output_id %in% "F-9", , drop = FALSE]
  expect_identical(nrow(r), 1L)
  expect_identical(r$level, "error")
  expect_match(r$message, "`figure:`", fixed = TRUE)
})
