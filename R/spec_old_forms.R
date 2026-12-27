# ============================================================================
#  The old forms of the SPEC, and what to write instead (canon 11-10
#  :377-:379, 11-12 :380, :433).  A reader reads the current form only: an
#  old form stops with the one line that says what to write instead -- a
#  classed condition, `tflspec_old_form` (`cnd$form` the form's id,
#  `cnd$where` the file or report; of the family `tflspec_spec_form`), that
#  a GUI reads as data.  The spec_version stop lists every line
#  (.old_form_lines()).  One table, one place: a reader that finds an old
#  form calls .old_form_stop(); an old key of a file is a row of that
#  file's one stop of its keys (R/spec_keys.R).
# ============================================================================

# The old built-in style names (next's `tfl_small`, `tfl_standard`) and the
# styles of the series that replaced them, by kind.  A name in this map is
# never read: a style lookup that is given one stops (.old_style_stop()).
.old_style_names <- list(
  tfl_small = c(table = "[page_small, style_table]", listing = "page_small"),
  tfl_standard = c(table = "[page_standard, style_table]", listing = "page_standard",
                   figure = "[page_standard, style_figure]"))

# What the new styles do not hold: next's `tfl_small` also set plan_style's
# font size and plan_paginate_rows 42; the page style `page_small` is
# page-only, so the study adds those cards if it wants them
.old_style_more <- paste0("(`tfl_small` also set `plan_style` font size and `plan_paginate_rows` 42, ",
                          "which `page_small` does not: add those cards if wanted)")

# Stop on the old style name `name` (a name of .old_style_names) given at
# `where`; `kind` ("table", "listing", "figure"; NULL: not known) names
# the one new style of that kind
.old_style_stop <- function(name, where, kind = NULL) {
  new <- .old_style_names[[name]]
  one <- if (!is.null(kind) && kind %in% names(new)) new[[kind]]
  instead <- if (!is.null(one)) sprintf("use `%s`", one) else
    sprintf("use %s, by the report's kind", paste0("`", new, "`", collapse = " / "))
  if (identical(name, "tfl_small")) instead <- paste(instead, .old_style_more)
  .old_form_stop("old_style_name", where, was = sprintf("the style name `%s`", name), instead = instead)
}

# Is `x` one text that is an old built-in style name?
.is_old_style_name <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) && x %in% names(.old_style_names)
}

# The old forms: `id`; the form as it was written (`was`); what to write
# instead (`instead`); the rule that ended it (`canon`: the package's own
# note, never shown).
# (A function: some lines are made by functions of other files,
# .rounding_instead().)
.old_forms <- function() {
  rows <- list(
    c("spec_version",
      sprintf("a study.yml with no `spec_version`, or one below %d", .spec_version),
      paste0("the SPEC's form changed (spec_version ", .spec_version, "): change the old forms ",
             "below that the study has, then write `spec_version: ", .spec_version, "` in study.yml"),
      "a study says its SPEC form; an old one is changed by hand, by the list"),
    c("patterns_dir", "spec/patterns/<name>.yml (a layer a report extends)",
      paste0("a pattern's page is a style of the study's copy of the series (",
             "spec/series/<series>/templates/<name>.yml with its `page:`), which ",
             "a report names as its template; its content the copied series' style_table.yml ",
             "`content:` cards or the reports' own; move it there and remove the folder"),
      "a study's page is its copy of the series"),
    c("sheet_pattern", "a sheets' `pattern` cell (a page configuration of the sheets, or a pattern file)",
      paste0("a report's template is the `template` cell of its row on the `report` sheet ",
             "(`<series>/page_small | <series>/style_table`: styles of the study's copy ",
             "of the series, spec/series/<series>/templates/<name>.yml); blank the `pattern` cell"),
      "a report's template names its page and look"),
    c("sheet_style_rows", "the page sheets' `@<name>` rows (a page configuration of the sheets)",
      paste0("a study's other style is a definition of its copy of the series ",
             "(spec/series/<series>/templates/<name>.yml, its `page:`), which a report's ",
             "`template` cell names (`<series>/<name>`); remove the rows"),
      "a study's other style is a definition of its copy of the series"),

    c("sheet_study_rows", "a row with no `output_id` on the page and table sheets (a study-wide look row)",
      paste0("move them into the study's series with tfl_series_look_from_sheets(sheets, ",
             "\"spec/series/<series>\") (it writes spec/series/<series>/templates/page_standard.yml and style_table.yml), ",
             "or edit those files (the Page tab); the sheets hold reports only"),
      "the sheets hold reports only"),

    c("item_fn_map", "a content item written as a map `{fn: <fn>, args: {...}}`",
      "write it `- <fn>: {<args>}`", "a content item is written `- <fn>: {<args>}`"),
    c("fig_tfl_image", "a figure's content item `tfl_image`",
      paste0("write it `- rtfplot: {<args>}` (what rtf_figures() takes), by rtfplot()'s names: ",
             .fig_tfl_image_names_text),
      "the content makes what rtfreporter places"),
    c("titles_at", "study.yml `settings: titles_at`",
      paste0("a title prints where it is written: a line of a report's `page: titles` above the ",
             "table, a line of its `page: header` in the running header; remove the setting"),
      "a line prints where it is written"),
    c("footnotes_at", "study.yml `settings: footnotes_at`",
      paste0("a footnote prints where it is written: a line of a report's `page: footnotes` below ",
             "the table, a line of its `page: footer` in the running footer; remove the setting"),
      "a line prints where it is written"),
    c("population", "a report's top-level `population:`",
      paste0("the report's data: its analysis set is written where its data says it -- a ",
             "subjects row's `population:`, a data map's `population:`, or the template's set ",
             "argument (tfl_set_report_set() writes it)"),
      "a report's analysis set is written where its data says it"),
    c("report_common", "a report's `common:` (`population`, `treatment`, `population_label`)",
      paste0("its `population` is written where the report's data says its set -- a subjects ",
             "row's `population:`, a data map's `population:`, or the template's set argument ",
             "(tfl_set_report_set() writes it); its `treatment` is not written (the arm is the ",
             "analyses' `by`, the template's group argument); its `population_label` is the ",
             "report's `tokens: {OUTPUT_POPULATION: <text>}`; remove `common:`"),
      "a report's analysis set is written where its data says it"),
    c("listing_data_map",
      paste0("a listing's `data:` map (`source: dataset` with `dataset`, `population`, `where`, ",
             "`sort` or `steps`), or the same map under `analysis: data:`"),
      paste0("write the listing's records as a `data:` row: `{id: <dataset in lower ",
             "case>_sub, from: <DATASET>, population: <set>, where: <condition>, arrange: [<sort>]}`, ",
             "with its `steps` as the row's `then:`. The listing prints the last row"),
      "a listing's records are a data row"),
    c("figure_data_map",
      "a figure's `data:` map (`source: code` with `steps`, `code` or `stats`; `source: ard`)",
      paste0("data must be a list of data rows: `data: [{id: <name>, from: <DATASET>, ",
             "population: <set>, where: <condition>, then: <R>}]`, a row of `code:` for R the keys ",
             "cannot say; the content reads the rows by id"),
      "a figure's data are data rows"),
    c("analysis_map", "a report's `analysis:` written as the map `{analyses: [...]}`",
      paste0("write `analysis:` as the list of the report's analyses ",
             "(`analysis: [{id: AGE, method: continuous, data: adsl_sub, variables: [AGE]}]`)"),
      "a report's analysis is a list of its analyses"),
    c("defaults_page", "spec/defaults.yml `page:` holding the page's own keys (rtf_page, header ...)",
      paste0("the study's page is its copy of the series: write it in spec/series/<series>/templates/",
             "page_standard.yml `page:` (and the other page styles it uses; a study's other style: a ",
             "definition of its own there); the tokens go under study.yml `tokens:`; remove the key"),
      "a study's page is its copy of the series"),
    # (spec/defaults.yml by step: canon 11-28 CANON-1; the page sets
    # complete: 11-29, the page sets row)
    c("report_page_tokens", "a report's (or a template's) `page: tokens:`",
      paste0("move the map to the report's top-level `tokens:` (before `page:`); a template ",
             "holds no tokens"),
      "a report's tokens are its top-level `tokens:`"),
    c("page_rtf_default_format", "a page's `rtf_default_format:` (the document's text defaults)",
      paste0("write its keys in the page's `rtf_style:` (the same names: font_size_half_points, ",
             "title_format ...); remove the key"),
      "rtf_style() replaces rtfreporter's rtf_default_format()"),

    c("defaults_styles", "spec/defaults.yml `styles:` (the study's page sets)",
      paste0("a style is a definition of the study's copy of the series: write each as ",
             "spec/series/<series>/templates/<name>.yml with its `page:` and ",
             "its cards (`content:`), which a report names as its template; remove the key"),
      "a style is a definition of the study's copy of the series"),
    c("defaults_content", "spec/defaults.yml `content:` (the study's default cards and its sets)",
      paste0("the study's default cards are its copy of the series: write them in ",
             "spec/series/<series>/templates/style_table.yml `content:`, each with an `id:` ",
             "(a set's: a style of its own there); remove the key"),
      "the study's default cards are its copy of the series"),
    c("defaults_data", "spec/defaults.yml `data:` (the study's data defaults and its sets)",
      paste0("a report's data are its own rows and its template's (spec/series/<series>/templates/",
             "<layout>.yml `data:`); remove the key"),
      "a report's data are its own rows and its template's"),
    c("defaults_ard_statistics", "spec/defaults.yml `ard_statistics:`",
      paste0("the study's ARD statistics are its copy of the part file `ard_statistics.yml` ",
             "(tflplanner copies it; tfl_read_ard_statistics() reads it); remove the key"),
      "the ARD statistics are a part file of the study"),
    c("defaults_ai", "spec/defaults.yml `ai:`",
      paste0("the AI kit's settings have one place, study.yml `ai:` (the same keys): move them ",
             "there"),
      "the AI kit's settings have one place, study.yml `ai:`"),
    c("defaults_analysis", "spec/defaults.yml `ard:` / `analysis:` (a layer of the analysis step)",
      paste0("the study's defaults lay nothing in the analysis step: a report's analyses are its ",
             "own `analysis:` (or its template's); remove the key"),
      "the study's defaults lay nothing in the analysis step"),
    c("defaults_options", "spec/defaults.yml `options:`",
      paste0("its keys are in two places: the look options (", .look_options_text(),
             ") are the series style's, in its `page: rtf_style:` (`rtf_document: font_lang`), ",
             "the rest are spec/options.yml `options:` (the rounding, `rounding:`)"),
      "the look options are the series style's; the rest are options.yml's"),
    c("options_name", "an option of spec/options.yml `options:` that is not rtfreporter's or tflspec's",
      paste0("options.yml `options:` holds rtfreporter's and tflspec's options (`rtfreporter.*`, `tflspec.*`); ",
             "set another package's in the setup code (study.yml `setup:`)"),
      "options.yml holds rtfreporter's and tflspec's options"),
    c("defaults_force", "spec/defaults.yml `force:`",
      .rounding_instead("sas"), "the study's rounding has one place, options.yml `rounding:`"),
    c("options_rounding", "the rounding in spec/options.yml `options:` (`rtfreporter.rounding`, `cards.round_type`)",
      .rounding_instead("sas", "and remove the option"),
      "the study's rounding has one place, options.yml `rounding:`"),
    c("series_settings", "study.yml `series_settings:`",
      paste0("a study changes a series's values in its copy of the series: move them into ",
             "spec/series/<series>/series.yml `values:` (tflplanner::tfl_series_values_set()), after ",
             "tflplanner::tfl_copy_templates()"),
      "a study changes a series's values in its copy of the series"),
    c("contents", "a report's `contents: {<name>: [items]}` (an object each, its own `template:`)",
      paste0("one report is one template: its content makes named objects, ",
             "`content: [{name: demog, from: ard, calls: [...]}, {name: ae_list, from: adae, ",
             "calls: [...]}]`, and its `page: layout:` places them by name, `[{object: demog}, ",
             "{object: ae_list, page_break: false}]` (a row with no `page_break: false` starts a ",
             "new page)"),
      "one report is one template"),
    c("ard_key", "a report's `ard:`",
      paste0("write `analysis:` (the same map): ", .ard_why),
      "a report's second step is its analysis step"),
    c("template_ard", "`template: {ard:}`",
      paste0("write `template: {analysis:}` (the same map): ", .ard_why),
      "a report's second step is its analysis step"),

    c("report_settings", "a report's `settings:` (its `file:`)",
      paste0("a report's RTF file and program are its TOC entry's (spec/toc.yml `file:`, ",
             "`program:`), else the study's (study.yml `settings: file`, `program`)"),
      "a report's file and program are its TOC entry's"),
    c("study_series", "study.yml `series:`",
      paste0("a study's series are copied, whole, into spec/series/<series>/ ",
             "(tflplanner::tfl_copy_templates()), which the study reads; remove the key"),
      "a study's series are copied whole into the study"),
    c("settings_shell_code", "study.yml `settings: shell_code`",
      "the AI kit's settings are study.yml `ai:`: write it `ai: shell_code:` (the same value)",
      "the AI kit's settings have one place, study.yml `ai:`"),
    c("ai_ask_when", "study.yml `ai: ask_when`",
      "`ai: run` (one or batch) replaces it; remove the key", "`ai: run` replaces `ai: ask_when`"),
    c("ai_footnotes_at", "study.yml `ai: footnotes_at`",
      "write `ai: shell_footnotes:` (footer or table, the same value)",
      "`ai: shell_footnotes` replaces `ai: footnotes_at`"),
    c("ai_titles_in_header", "study.yml `ai: titles_in_header`",
      paste0("it is taken from the study's page configuration (the tokens its header ",
             "prints); remove the key"), "the page configuration says the header's tokens"),
    c("report_layers", "a report's top-level `layers:`",
      paste0("a figure's content is cards: write each under `content:` ",
             "(`- <function>: {...}`), after the template's"),
      "a figure's content is cards"),
    c("report_outputs", "a report file's `outputs:` and `base:` (several reports in one file)",
      "one report a file: write each in its own spec/outputs/<id>.yml", "one report a file"),
    c("ard_study_rounding", "the ARD sheets' `study` key `rounding` (study.yml `keys: rounding`)",
      .rounding_instead("sas", "and remove the row"),
      "the study's rounding has one place, options.yml `rounding:`"),
    c("ard_study_output", "the ARD sheets' `study` key `output` (study.yml `keys: output`)",
      paste0("the place of the ARD is fixed (each report's output/ard/report/<id>.rds; a run ",
             "collects them into output/ard/ard.rds): remove the key"),
      "the place of the ARD is fixed"),
    c("header_n_column", "the tables sheet's column `header_n`",
      paste0("it is named `col_header_values` (the same value, plan_col_header(values = )): ",
             "rename the column"), "the column is named as plan_col_header()'s argument"),
    # (the study's rounding has one place, options.yml `rounding:`: R/spec_options.R)
    c("settings_rounding", "study.yml `settings: rounding`",
      .rounding_instead("sas", "and remove the setting"),
      "the study's rounding has one place, options.yml `rounding:`"),
    # (a template definition's keys, R/tpl_chain.R; plan 14 and 8.2 row 4)
    c("template_defaults", "a template definition's `defaults:` block",
      paste0("write each default inside its param, `params: <name>: default: <value>` (a child ",
             "definition writes only `default:` and keeps its parent's type)"),
      "a default is written inside its param"),
    c("template_template", "a template definition's `template:` (its name)",
      "write `name: <its file's name>`", "a definition names itself with `name:`"),
    c("template_kind", "a template definition's `kind:`",
      paste0("leave it out: a template's kinds come from its blocks and cards (the kinds table, ",
             "inst/spec/kinds.yml), and a report says its own `kind:`"),
      "a template's kinds come from its blocks and cards"),
    c("template_style", "a template definition's `style:`",
      paste0("write `extends: [<its page style>, <its look>]` ([page_standard, style_table], ",
             "page_small ...: definitions of the same series); a definition extends its styles"),
      "a definition extends its styles"),
    c("settings_style", "study.yml `settings: style`",
      paste0("the study's page is its copy of the series' `page_standard` (spec/series/<series>/",
             "templates/page_standard.yml `page:`); a report names another page style as its ",
             "template (`template: {name: [<series>/page_small, <series>/style_table]}`); ",
             "remove the setting"),
      "a study's page is its copy of the series"),
    c("old_style_name", "an old built-in style name (`tfl_small`, `tfl_standard`)",
      paste0("a style is a definition of the series: a page style (`page_standard`, ",
             "`page_small` for `tfl_small`) and the kind's look (`style_table`, ",
             "`style_figure`), by the report's kind; ", .old_style_more),
      "a style is a definition of the series"),
    c("report_extends", "a report's `extends:`",
      paste0("a report names its template, `template: {name: <series>/<template>}`; what `extends:` ",
             "laid under it (spec/defaults.yml) is the study's copy of the series (",
             "spec/series/<series>/templates/page_standard.yml, style_table.yml ...); remove the key"),
      "a report names its template"),
    c("report_style", "a report's `style:`",
      paste0("name the style as the report's template, `template: {name: <series>/<style>}` ",
             "(page_small ...: a definition of the study's copy of the series); remove the key"),
      "a report names its style as its template"),
    c("template_style_name", "a template's `style:` naming a built-in look (`tfl_standard`, `tfl_small`)",
      paste0("a look is a style of the study's copy of the series: `style: ",
             "page_small+style_table` (spec/series/<series>/templates/page_small.yml) for ",
             "the small one; the standard one is the default, remove `style`"),
      "a look is a style of the study's copy of the series"),
    c("report_last_step", "a report's `last_step:`",
      "a report is made to its last step, `page`, always; remove the key",
      "a report is made to its last step"),
    c("template_args", "a report's `template: args:` (the template's arguments under `args:`)",
      paste0("write each argument directly under `template:`, beside `name:` ",
             "(`template: {name: demog, by: TRT01A}`)"),
      "a template's arguments are written beside its name"),
    c("template_steps", paste0("a report's `template:` step sections or parts (`data:`, `analysis:`, ",
                               "`content:`, `page:` holding arguments)"),
      "write each argument directly under `template:`, beside `name:`",
      "a template's arguments are written beside its name"),
    c("template_preset", "a report's bare `template: <name>` (a figure design's preset)",
      paste0("name a template of the study's series, `template: {name: <series>/<template>}` ",
             "(km_simple, forest_hr ...); a figure the design draws names ",
             "`[<series>/page_standard, <series>/style_figure]`"),
      "a report names a template of the study's series"),
    c("fig_design_keys", "a figure report's `plot:`, `plots:` and `compose:` (a figure designer's settings)",
      paste0("write the figure's settings as its content's cards after its first card ",
             "(`- labs: {...}`, `- theme: {...}`, `- scale_colour_manual: {...}`)"),
      "a figure's settings are cards of its content"),
    c("fig_design", paste0("a figure designer's design (the designer's layers as a figure's content, ",
                           "`- km_curve: {...}`, or its data steps)"),
      paste0("write the figure as a report of a template of the study's series ",
             "(`template: {name: <series>/f_km}`), or its content as cards: `- ggplot: {...}` ",
             "(or `ggsurvfit`, `ggcuminc`) first, the figure's functions, `- rtfplot: {...}` last"),
      "a figure is a template of the study's series, or its content's cards"),
    c("old_template_name", "an old name of a template of the bundled series",
      paste0("write its new name (", .tpl_renamed_series, "/t_summary, f_km, page_standard ...)"),
      "the bundled series' templates were renamed"),
    c("series_styles", "series.yml `styles:` (the series' page sets)",
      paste0("a style is a definition of the series, templates/<name>.yml with its `page:`, which a ",
             "template extends (`extends: <name>`)"),
      "a series is closed: its styles are its definitions"),
    c("template_compare_args",
      paste0("a template's `risk_diff` and `risk_diff_arms` (t_hierarchy), `ref` and `comparison` ",
             "(f_forest_hr)"),
      paste0("the control group is `ref_group` and the group compared with it `compare` (a list; one ",
             "group for now), the same in every template: `ref_group: Placebo` and `compare: [Drug X]` ",
             "(for t_hierarchy the difference is taken as `compare` minus `ref_group`, and `ref_group` ",
             "switches the risk difference on)"),
      "one name for the control group and the groups compared, in every template"),
    c("figure_key", "a report's or a template's `figure:` (a figure content function, `figure: km_curves`, `figure: {name, args}`)",
      paste0("write the function as the one card of `content:`, its arguments in it ",
             "(`content: [{km_curves: {by: TRT01A, time_unit: months}}]`, `- forest_hr: {...}`)"),
      "a figure content function is a card of `content:`"))
  m <- do.call(rbind, rows)
  data.frame(id = m[, 1L], was = m[, 2L], instead = m[, 3L], canon = m[, 4L],
             stringsAsFactors = FALSE)
}

# Why the old key `ard:` went (the report's map, a template SPEC's part, a
# step of `extends`)
.ard_why <- "a report's second step is its analysis step, which makes its ARD (`ard:` -> `analysis:`)"

# The old form `id` as one line, "<was> is no longer read: <instead>." (a
# check's problem text, where nothing stops; an old key's line in a file's
# one stop of its keys, R/spec_keys.R).  `instead` replaces the table's
# text where the place knows better (a series by name, the value written).
.old_form_text <- function(id, instead = NULL) {
  f <- .old_forms()
  r <- f[f$id == id, , drop = FALSE]
  if (!nrow(r)) stop(".old_form_text(): no old form ", id, call. = FALSE)
  sub("[.]+$", ".", sprintf("%s is no longer read: %s.", r$was, instead %||% r$instead))
}

# A stop on one old WORD of a file (a key, a param, a sheet) that this version does not read: the
# message is for people; the fields are for a program that shows the person where to look (the app's
# dialog reads them, never the message's text, so a new wording cannot break it).  `key` the word as
# the file has it, `write` the word to write instead (NA: none, the word is to be taken out),
# `under` the key that holds it where that tells it from another (`figure_style` for `colors`; NA).
# The class `tflspec_old_word` is added to a plain error: nothing that handled it before changes.
.old_word_stop <- function(message, key, write = NA_character_, under = NA_character_) {
  stop(structure(class = c("tflspec_old_word", "error", "condition"),
                 list(message = message, call = NULL, key = key, write = write,
                      take_out = is.na(write), under = under)))
}

# Stop on the old form `id` found at `where` (a file, a report: "tfl_read_
# study_spec(): spec/patterns/"); `was` and `instead` replace the table's
# text where the place knows better (a series by name); `more`, lines
# printed under the one line (the YAML to write, indented)
.old_form_stop <- function(id, where, was = NULL, instead = NULL, more = NULL, key = NULL, write = NULL) {
  f <- .old_forms()
  r <- f[f$id == id, , drop = FALSE]
  if (!nrow(r)) stop(".old_form_stop(): no old form ", id, call. = FALSE)
  msg <- sub("[.]+$", ".", sprintf("%s: %s is no longer read: %s.", where, was %||% r$was,
                                   instead %||% r$instead))
  if (length(more)) msg <- paste(c(msg, paste0("  ", more)), collapse = "
")
  stop(structure(class = c("tflspec_old_form", "tflspec_spec_form", "error", "condition"),
                 list(message = msg, call = NULL, form = id, where = where,
                      key = key, write = if (is.null(write)) NA_character_ else write, take_out = FALSE,
                      under = NA_character_)))
}

# A figure's content item `tfl_image` (its old name) -> rtfplot (canon 11-29,
# #1033 P3): its arguments by rtfplot()'s names; `format` and `file` (the
# file it is saved as, which rtfplot() does not take) as they are
.fig_tfl_image_names <- c(width_in = "render_width", height_in = "render_height",
                          dpi = "render_dpi")
.fig_tfl_image_names_text <- paste0(
  "`width_in` is `render_width`, `height_in` `render_height`, `dpi` `render_dpi` ",
  "(`format` and `file` as they are)")

# Stop on a figure's content item `tfl_image` (`args` its arguments) at
# `where`: the line says the item to write, its arguments renamed
.fig_tfl_image_stop <- function(where, args = list()) {
  args <- if (is.list(args)) args else list()
  nm <- names(args) %||% character()
  hit <- nm %in% names(.fig_tfl_image_names)
  nm[hit] <- .fig_tfl_image_names[nm[hit]]
  val <- vapply(args, function(v) {
    v <- if (is.atomic(v) && length(v) == 1L && !is.na(v)) as.character(v) else "..."
    if (grepl("^[A-Za-z0-9_.]+$", v)) v else paste0("'", gsub("'", "''", v, fixed = TRUE), "'")
  }, "")
  new <- sprintf("- rtfplot: {%s}", if (length(nm)) paste(paste0(nm, ": ", val), collapse = ", ") else "")
  .old_form_stop("fig_tfl_image", where,
                 instead = sprintf("write it `%s` (what rtf_figures() takes), by rtfplot()'s names: %s",
                                   new, .fig_tfl_image_names_text))
}

# Every old form and what to write instead, one line each ("- was -> instead"):
# the spec_version stop's list, and the help's
.old_form_lines <- function() {
  f <- .old_forms()
  f <- f[f$id != "spec_version", , drop = FALSE]
  sprintf("- %s -> %s", f$was, f$instead)
}

# The known name closest to `k` (2 edits or fewer, or one the start of the
# other), NA when none is close
.near_name <- function(k, known) {
  if (!length(known) || length(k) != 1L || is.na(k)) return(NA_character_)
  # (the edits a typo may have scale with the key: a short key one letter
  # added or dropped -- a letter changed makes another word, `date` / `data`
  # --, a longer one two edits)
  a <- utils::adist(k, known, counts = TRUE)
  d <- drop(a)
  sub <- drop(attr(a, "counts")[, , "sub"])
  ok <- if (nchar(k) < 5L) d <= 1L & sub == 0L else d <= 2L
  near <- which(ok | startsWith(known, k) | startsWith(k, known))
  if (length(near)) known[near[which.min(d[near])]] else NA_character_
}

# study.yml read as a list (`study`; `dir` the study folder, NULL when not
# known): its keys are the list's (R/spec_keys.R), every one it does not
# take -- an old form among them -- in one stop.  `file`, the study.yml it
# was read from, also checks its spec_version (a list given in code has
# none to check).  Both readers of study.yml call it: tfl_read_study_spec()
# and .tr_study(); so does the converter, on the sheets' study.  Its
# value: `study` without the keys it does not take (what a reader that
# gathers the problems, .spec_keys_collect(), goes on with).
.study_yml_form_check <- function(study, dir = NULL, file = NULL) {
  if (!is.list(study)) return(invisible(study))
  # (once a call, R/call_once.R: each resolve of a report checked it again;
  # across calls while the study's spec files are as they were, tflspec#1392)
  stamp <- if (is.character(dir) && length(dir) == 1L) .spec_files_stamp(dir, outputs = FALSE)
  if (!is.null(stamp)) {
    return(invisible(.keep_pure("study_yml_check", list(study, dir, file, .kept_state(), stamp),
                                function() .study_yml_form_check_now(study, dir, file))))
  }
  invisible(.once("study_yml_check", list(study, dir, file, .call_once_options()),
                  function() .study_yml_form_check_now(study, dir, file)))
}
.study_yml_form_check_now <- function(study, dir, file) {
  if (!is.null(file)) .check_spec_version(study[["spec_version"]], file)
  p <- .study_yml_key_problems(study, dir, file %||% "study.yml")
  .spec_keys_raise(p)
  invisible(.study_yml_clean(study, p))
}

# ---- a report's keys: a closed list (R/spec_keys.R) -------------------------

# The keys of a report file (.spec_keys' part "report"): `key`, `kinds`,
# `field`.  The reader, the writer and .output_fields read it.
.output_keys <- .spec_keys[.spec_keys$part == "report", c("key", "kinds", "field")]

# A report's keys (`keys`; `kind` its kind) checked against the list: the
# writer's, of the parts a report holds beside its fields (`who` the
# report, "tfl_write_output(): T-1"); every key it does not take in one stop
.output_keys_check <- function(keys, kind, who) {
  x <- stats::setNames(vector("list", length(keys)), keys)
  .spec_keys_raise(.spec_keys_find(x, "report", who, kind = as.character(kind %||% "")[1L]))
  invisible()
}

# ---- the old names of the bundled series' templates ---------------------------
# (canon 12-14, the name rows; spec 9-3-3, SR1191).  The one map of old ->
# new names: the readers stop on an old name (.tpl_old_name_stop(), the old
# form `old_template_name`).  (A rename script must leave this part and its
# test as they are: the old names here are the point.)

# The bundled series whose names changed
.tpl_renamed_series <- "tflspec_v1"

# Its old template names -> the new ones (canon 12-14).  The A4 page
# styles are removed: a report on one uses the Letter one and says
# `page: rtf_page: {paper_size: A4}` itself (.tpl_renamed_a4).
.tpl_renamed <- c(
  standard_letter = "page_standard", small_letter = "page_small",
  standard_a4 = "page_standard", small_a4 = "page_small",
  standard_table_style = "style_table", standard_figure_style = "style_figure",
  tflspec_summary = "t_summary", tflspec_hierarchy = "t_hierarchy",
  tflspec_shift = "t_shift", tflspec_event = "t_event", tflspec_by_visit = "t_by_visit",
  tflspec_listing = "l_records", tflspec_box = "f_box", tflspec_trend = "f_trend",
  forest_hr = "f_forest_hr", km_1 = "f_km", km_simple = "f_km_fn",
  demog_baseline = "t_dm_baseline",
  tflspec_listing_summary = "t_listing_summary", tflspec_pk_conc = "t_pk_conc")

# The removed A4 page styles (their new name is the Letter one's)
.tpl_renamed_a4 <- c("standard_a4", "small_a4")

# The old bundled names among the template names `x` ("<series>/<name>",
# several as a list or joined by "+"), as written
.tpl_old_names <- function(x) {
  x <- as.character(unlist(x, use.names = FALSE))
  x <- x[!is.na(x) & grepl("/", x, fixed = TRUE)]
  x <- unlist(lapply(x, .tpl_name_parts), use.names = FALSE)
  s <- sub("/.*$", "", x)
  x[s == .tpl_renamed_series & sub("^[^/]*/", "", x) %in% names(.tpl_renamed)]
}

# The new form of the old name `old` (a bare name of .tpl_renamed)
.tpl_new_name_text <- function(old) {
  new <- paste0("`", .tpl_renamed_series, "/", .tpl_renamed[[old]], "`")
  if (old %in% .tpl_renamed_a4) {
    paste0(new, " with the report's `page: rtf_page: {paper_size: A4}` (the A4 page styles ",
           "are removed)")
  } else {
    new
  }
}

# Stop on the old bundled name `old` (a bare name of .tpl_renamed) found at
# `where`; `study_dir` the study's folder when known
.tpl_old_name_stop <- function(old, where, study_dir = NULL) {
  dir <- if (is.null(study_dir)) "<study folder>" else study_dir
  .old_form_stop("old_template_name", where,
                 was = sprintf("the old template name `%s/%s`", .tpl_renamed_series, old),
                 instead = sprintf("it is %s now: write it in %s's files", .tpl_new_name_text(old), q(dir)))
}

# A report's template names (`name`, as read) checked: an old bundled name stops
.tpl_old_name_check <- function(name, where, study_dir = NULL) {
  old <- .tpl_old_names(name)
  if (length(old)) .tpl_old_name_stop(sub("^[^/]*/", "", old[[1L]]), where, study_dir)
  invisible()
}

# A definition's `extends:` name `p` checked (`dir` its templates folder):
# in the bundled series an old name stops; in another series (a company's,
# made from the bundled one) an old name that is no file of its own does
.tpl_old_extends_check <- function(p, dir, where) {
  if (!p %in% names(.tpl_renamed)) return(invisible())
  own <- basename(dirname(dir)) != .tpl_renamed_series
  if (own && file.exists(file.path(dir, paste0(p, ".yml")))) return(invisible())
  .tpl_old_name_stop(p, where)
}

# A template's arguments before the control group and the groups compared had
# one name in every template (`risk_diff`, `risk_diff_arms`; `ref`,
# `comparison`): stops when the report writes one of them to a template that
# has the new ones, naming `ref_group` and `compare` with the report's own
# values (`risk_diff_arms: [A, B]`, A minus B: `ref_group: B`, `compare: [A]`).
# `given`: the report's arguments; `bad`: those that are no argument.
.tpl_compare_names_old <- c("risk_diff_arms", "risk_diff", "ref", "comparison")
.tpl_compare_names_stop <- function(given, bad, names_ok, template, who) {
  if (!all(c("ref_group", "compare") %in% names_ok)) return(invisible())
  # (a child template, a company's, with a param of the old name: the series' template has the new ones)
  own <- intersect(.tpl_compare_names_old, names_ok)
  if (length(own)) {
    .old_form_stop("template_compare_args", paste0(who, ": ", template),
                   was = paste0("the template's param ", paste0("`", own, "`", collapse = ", ")),
                   instead = paste0("the control group is `ref_group` and the group compared with it `compare` ",
                                    "(a list), the same in every template: rename it in the template ",
                                    "(its default, its description) and where the template reads it"))
  }
  old <- intersect(.tpl_compare_names_old, bad)
  if (!length(old)) return(invisible())
  chr <- function(v) {
    v <- as.character(unlist(v))
    v[!is.na(v) & nzchar(v)]
  }
  arms <- chr(given[["risk_diff_arms"]])
  ref <- chr(given[["ref"]])
  if (!length(ref) && length(arms) == 2L) ref <- arms[[2L]]
  cmp <- chr(given[["comparison"]])
  if (!length(cmp) && length(arms) == 2L) cmp <- arms[[1L]]
  atom <- function(v) if (grepl("^[^][,{}#:'\"[:space:]]([^][,{}#:'\"]*[^][,{}#:'\"[:space:]])?$", v)) v else
    paste0("'", gsub("'", "''", v, fixed = TRUE), "'")
  lines <- c(
    if (length(ref)) sprintf("`ref_group: %s`", atom(ref[[1L]])) else if (!identical(old, "comparison")) "`ref_group: <the control group>`",
    if (length(cmp)) sprintf("`compare: [%s]`", paste(vapply(cmp, atom, ""), collapse = ", ")) else
      if ("risk_diff" %in% old || "risk_diff_arms" %in% old) "`compare: [<the group compared>]`")
  rd <- if (any(c("risk_diff", "risk_diff_arms") %in% old)) {
    "; `ref_group` switches the risk difference on, the difference is `compare` minus `ref_group`" } else ""
  off <- identical(old, "risk_diff") && isFALSE(as.logical(given[["risk_diff"]])[1L])
  # (the fields: the word of the report's file, and the one to write where it is a plain rename)
  .old_form_stop("template_compare_args", paste0(who, ": ", template),
                 was = paste0("`", old, "`", collapse = ", "),
                 instead = if (off) "leave it out (`ref_group` not written: no risk difference)" else
                   paste0("write ", paste(lines, collapse = " and "), rd),
                 key = old[[1L]], write = if (identical(old[[1L]], "ref")) "ref_group")
}
