# A report SPEC that names a series template, as a report SPEC of its own cards (package C).
#
# The loader is thin: the template's params (tfl_arg_defs(template =), the
# one definition) take the report's values over their defaults, the series'
# and the study's values fill the tags (.series_resolve()), and the
# template's `data:` rows, analysis items, content and page get their
# "{name}" spots filled.  The result is what tfl_read_output() gives for a
# report SPEC file; the generator reads it as it reads any report.
#
#   "{name}"        a whole value: the param's value as it is (a vector is
#                   spliced into a list; NULL drops the key)
#   "... {name} ..." inside text or R: the value as text
#   "{{" / "}}"     a brace
# Inside an item with `params:`, a "{p}" of one of those params is the
# item's (the generator's one-row function's argument): left as written.
# The item's `conditions:` rows are the template's values, filled in.
# The template's `derive:` names (one operation each, in order) are filled
# in the same way; they are not arguments (.tr_derive()).  Its `check:`
# items (fail: one operation, message:) stop the rules between arguments.

#' A report's template with its values filled in
#'
#' Reads the report's template (`template: name: <series>/<template>`), puts
#' the report's arguments (directly under `template:`, next to `name:`;
#' `template: args:` and step sections holding arguments are not accepted and
#' stop) over the template's defaults, resolves the
#' series' and the study's values (`!series`, `!study`, `!fixed`), fills in
#' the `"{name}"` spots of the template's `data:` rows, analysis items,
#' content and page, and merges the report's own `data:` rows into the
#' template's by id, key by key -- but a report row's `where:` is added to the
#' template's conditions (both hold) and its `then:` runs before the template's
#' step (`!unset` takes the template's away); a report row with
#' `code:` makes the whole data, and replaces the template's row of its id.  The result is a plain
#' report SPEC, as [tfl_read_output()] reads one.
#'
#' The template's `page:` holds the page's defaults; the report's `page:`
#' changes only what it writes: a call's arguments (`rtf_page`, ...) and
#' `tokens` name by name, a band's lines by number (and the blocks `first`
#' and `last`), a line's cells one by one.  An unnamed sequence of lines
#' replaces the band's numbered lines.  `!unset` stays in the page, to drop
#' that cell, line, block or band when the page is resolved over the page
#' settings ([tfl_resolve_output()]); [tfl_page_origins()] says which layer
#' gave each field.
#'
#' A report's value replaces the default, but for an argument of a map type
#' whose default is the series' (`!series K`, such as `formats`): the
#' report's map is put over the series' map name by name.  A name the report
#' writes replaces the series' value of that name (a map value merges into
#' the series' map of that name, in the same way), a name whose value is
#' `!unset` is removed, and the names the report does not write keep the
#' series' values.
#'
#' An argument the report writes `~` (YAML null) is not given: the
#' default applies, as when it is left out.  None (the argument not
#' passed) is `!unset`; `NULL` itself is `!r NULL`.  A list argument
#' (`list<...>`) the report gives is never empty, has no `""` or `NA`
#' entry, and is not a map where a sequence is declared: such a value
#' stops, naming the argument.
#'
#' An analysis item's `analyses:` (`per`, `ids`) says its analyses: `per:
#' variable` one a variable (its id the variable's entry in `ids`, else the
#' variable's name); `per: level` or `per: [columns]` one row whose
#' `analysis_per` tells the generator how to name the analyses; no `per`
#' one analysis, the item's id.  `per: level` with an `id_prefix` (may be
#' empty) names the depths `<prefix>_ANY`, `<prefix>_L1`, ... (no prefix: `ANY`,
#' `L1`, ...), each replaced by its entry in `ids`.  `per: [columns]` makes an
#' analysis a value of the columns (joined by `_`: `ALT`, `ALT_HIGH`), on an
#' item with condition rows or without (each call's rows by their own value);
#' its `ids` give some values an id of their own (`{ALT: ALT_SHIFT}`).  An item's `conditions:` is a data frame,
#' one row a run, its columns the item's `params` (and `analysis_id`, a
#' row's own id, when a row gives one): the template's rows first, then the
#' report's (`"{conditions}"`).
#'
#' A template's `derive:` map gives names of its own, each one operation on
#' the arguments' values, worked out in the order written once the
#' arguments are known; the template's `data:`, `analysis:`, `content:`,
#' `page:` and later `derive:` entries use them as `"{name}"`, as an
#' argument.  A derived name is not an argument: it has no card, is not in
#' the result's `"args"`, a report cannot give it and it cannot be a param's
#' name.  The operations (one a name; another key stops):
#' \describe{
#'   \item{`value: x`}{`x` as it is filled in.}
#'   \item{`if: x, then: a, else: b`}{`a` when `x` is something (not
#'     nothing, `FALSE`, `""` or empty), else `b` (default nothing).  With
#'     `is: v`, when `x` is the value `v`; with `has: v`, when the list
#'     `x` holds the value `v` (text, after `as.character()`; `v` is filled
#'     in, as `{name}`).  An
#'     `if:` takes `is:` or `has:`, not both.}
#'   \item{`last: x`}{the last element of the list `x`.}
#'   \item{`but_last: x`}{all but the last (nothing for fewer than two).}
#'   \item{`first: x`}{the first element of the list `x`.}
#'   \item{`rest: x`}{all but the first (nothing for fewer than two).}
#'   \item{`join: x, sep: s`}{the elements as one text, `s` between them
#'     (default `", "`).}
#'   \item{`keys: x, prefix: p`}{a map `p1: x1, p2: x2, ...`.}
#'   \item{`each: x, to: t`}{a list, `t` filled in once an element of `x`:
#'     a row of a table (a map) gives its columns as names inside `t` (a
#'     column the row leaves out is nothing), any other element is
#'     `"{item}"`.  A row's column (or `item`) named as an argument or a
#'     derived name stops: a name inside `t` means one thing.}
#'   \item{`pairs: x, key: k, value: v`}{a map from the table `x` (a list of
#'     rows): each row's column `k` the name, its column `v` the value, in
#'     the rows' order.  A row without `k` gives nothing; one
#'     without `v` gives nothing for its name.  A name twice stops.  With
#'     `indent: i`, the value is a text and the row's column `i` how many
#'     levels it is indented (a whole number; left out, 0): four
#'     non-breaking spaces a level, as rtfreporter's `plan_stub()`.}
#'   \item{`given: [name, ...]`}{`TRUE` when the report itself set any of
#'     these arguments (a default, a series' or a study's value does not
#'     count, nor one the report writes out at the template's default),
#'     else nothing.  A name that is not a param of the template
#'     stops.}
#'   \item{`tokens: x`}{the names of the `{name}` (or `{name:format}`) spots
#'     in the texts of `x`, a cell template or a map of them, in order, once
#'     each: the statistics a table's cells show.}
#'   \item{`unique: x`}{the elements of the list `x` once each, in order
#'     (`unique: ["{a}", "{b}"]`: those of `a`, then those of `b` not in
#'     `a`).}
#'   \item{`wrap: x, width: n`}{the text `x` with line breaks, at the spaces
#'     between words, so that a line is no longer than `n` characters; a
#'     `width` that is nothing or `!unset`: `x` as it is.}
#'   \item{`pick: x, from: m, else: d`}{for each name in the list `x`, its
#'     text in the map `m`, else in the map `d`, else the name itself.  One
#'     plain text in place of a map holds for every name.}
#'   \item{`label: x`}{the label of the variable named `x`: the study's code
#'     list `variable` (its codes the variables' names), else the name
#'     itself.}
#'   \item{`header: x, auto: a, fit_keys: k, fit_must: m`}{a table's column header: the cells `x`
#'     (the report's `col_header`, else the template's default) when they have a line or a cell for every
#'     column variable `k` and column `m`, else the automatic cells `a`; a header the report itself
#'     writes is used as it is (its misfit stops, the check of `col_header`).}
#'   \item{`codelabel: x, of: v, rows: r`}{the labels of the codes `x` in the code
#'     list of the variable `v` (the report's, else the study's) (a code with no label is its own); `rows: true`: a row
#'     `item` (the code), `item_label` each, for `each:`.}
#'   \item{`codelist: x, without: w`}{the values of the code list of the
#'     variable `x` (the report's, else the study's), in its order, without those of `w`;
#'     nothing when neither has a code list of `x`.}
#'   \item{`percent: x`}{the number `x` as percent, without the sign: `"95"`
#'     for 0.95 (a confidence level in a title).}
#' }
#' Each gives nothing for an empty `x`.  A value that is nothing drops its
#' key, its list element, and an item whose map is left empty; so a content
#' item written `plan_total: "{total_args}"` with `total_args: {if:
#' "{total}", then: {position: last}}` is left out when `total` is off.
#'
#' A template's content card, data row or analysis row, and a report's own
#' content card, may carry `when:`, a key of the item (a card is its one
#' function key with `when:` beside it, a named plot's own cards too), in two forms and no R: `when:
#' "{x}"` places the item when the param `x` is true (`x` must be a logical
#' param), and `when: {x: value}` when `x` equals the value (text, after
#' `as.character()`; a list of values: one of them; a list param never
#' equals).  `x` is a param of the template or a name of its
#' `derive:` (`"{x}"` places the item when its value is `TRUE`).  Any
#' other form stops, naming the template or report and the item.  It is read
#' once the params and `derive:` are set, before the rows and cards are
#' filled in, and taken off the items placed.  An item whose condition fails
#' is not placed; the result's attribute `"not_placed"` lists them, a data
#' frame with `kind` (`"card"`, `"data"`, `"analysis"`), `layer` (`"template"`
#' for the template's own lists, `"report"` for the report's own cards), `id`
#' (the row's, or `NA`), `position` (its place in the list it came from), `fn` (a card's
#' function, or `NA`), `reason` (`"risktable is false"`, for the console),
#' and the condition as data, for a screen that words it in its own
#' language: `param` (the param's name), `expect` (a list column: `TRUE`
#' for the first form, the value or values for the second) and `value` (a
#' list column: the param's value).  The attribute `"conditions"` is the same
#' for every item that carried a `when:`, placed or not, in the order read,
#' with a last column `placed` (logical); a placed item's `reason` is the
#' positive sentence (`"flag is true"`, `"mode is b"`, `"mode is one of b,
#' c"`), so a card can show its condition.  `"not_placed"` is its rows with
#' `placed` `FALSE`, without that column.  For example `when: {conf_band:
#' [pointwise, hall_wellner]}` places a card when `conf_band` is either.  A value that
#' is only there to make a card or row empty is a `when:`; `derive:` stays
#' for values it works out.
#'
#' A template's `check:` list states rules between its arguments.  Each
#' item has two keys: `fail:` (one `derive:` operation, as above) and
#' `message:` (text, `"{name}"` filled in).  The items are worked out in
#' order once `derive:` is; when an item's `fail` is something (the `if:`
#' rule), resolving stops with `<template>: <message>`.  An item may also
#' list `args:`, the params the rule asks for (one of them is enough): when
#' all of them are empty, it stops with the error of a required argument left
#' empty (class `tflspec_template_args_missing`, the one a screen shows as a
#' note).  With one of them filled in, or with no `args:`, it stops with the
#' message (class `tflspec_template_refused`: its `args`, and as `text` the
#' message alone, for a screen that shows it at the arguments).  An
#' item may list `marks:` too, the fields a screen marks when the rule stops:
#' the one to change first, the missing or conflicting one after it.  It does
#' not change the check; the refused error's `args` are the `marks:`, else the
#' rule's `args:`.  A name in `marks:` that is no param of the template stops
#' as `args:` does.  An
#' unknown key, a missing `fail` or `message`, or a `check:` that is not a
#' list stops too.
#' An operation inside `then`/`else` is not worked out: derive a name for it
#' and write `"{name}"`.
#'
#' A study reads its own copy of the series and the template
#' (`<study>/spec/series/<series>/`, `tflplanner::tfl_copy_templates()`) and nothing
#' else: a template it has not copied stops, with the call that copies it.
#' Only a study given without its folder (`study.yml` read as a list, or
#' `NULL`) reads the source folders ([tfl_series_dir()]).  A `study.yml`
#' with `series_settings:` stops: a study's series values are in its copy
#' of `series.yml` (`tflplanner::tfl_series_values_set()`).
#'
#' @param report A report SPEC (a list, as read, or a `tfl_output`) or its
#'   file.
#' @param template A template, `"<series>/<template>"`; default the report's
#'   `template: name:`.
#' @param study The study: the study folder, its `study.yml` file, or
#'   `study.yml` read as a list (`settings:`; with attribute `"study_dir"`,
#'   the study folder, it reads that study's copies); `NULL` for none.
#' @return A `tfl_output` (the report as a report SPEC).  Its attribute
#'   `"args"` holds the template's arguments as used, and `"origins"` where
#'   each came from (`"report"`, `"template"`, `"series"` -- a `!series`
#'   value, from the study's copy of `series.yml` --, `"study"` -- a
#'   `!study` value, from `study.yml`, or its fallback's origin --, `"fixed"`).
#'   Its attribute `"from"` holds `page`: for each page key, band, block and
#'   line, the definition of the chain that last set it, or `"report"` (a
#'   named character vector: `"rtf_page"`, `"rtf_page.margin_top_in"`,
#'   `"header"`, `"header.first"`, `"header.first.1"`, `"footer.1"` ...).
#' @seealso [tfl_arg_defs()], `tflplanner::tfl_copy_templates()`, [tfl_series_dir()]
#' @examples
#' report <- list(
#'   id = "T-14-1-1", kind = "table",
#'   template = list(name = "tflspec_v1/t_dm_baseline",
#'                   continuous = "AGE", categorical = c("SEX", "RACE")))
#' out <- tfl_template_resolve(report)
#' # the arguments used, and where each came from
#' attr(out, "args")[c("population", "by", "continuous")]
#' attr(out, "origins")[c("population", "by", "continuous")]
#' @export
tfl_template_resolve <- function(report, template = NULL, study = NULL) {
  .tr_resolve(report, template, study)
}

# The report and its template as the resolver reads them, before the
# arguments: the report read, its study, the template's definition with its
# series' values, the report's given arguments.  The resolver and the data
# card's map (R/tpl_data_fields.R) start from the same one.
.tr_prepare <- function(report, template, study, who) {
  if (is.character(report) && length(report) == 1L) {
    if (!file.exists(report)) stop(who, ": no file ", report, call. = FALSE)
    report <- .series_read_yaml(report)
  }
  if (!is.list(report)) stop(who, ": `report` is a report SPEC (a list) or its file.", call. = FALSE)
  # (a report as tfl_read_output() reads it: in its file's form, its template
  # arguments beside `name:`, as the report fold gives it)
  if (inherits(report, "tfl_output")) report <- .output_to_list(report)
  study <- .tr_study(study, who)
  # (the study's ARD methods say which keys an analysis takes)
  old <- .study_catalogs_use(attr(study, "study_dir"))
  if (length(old)) on.exit(.ctx_set(old), add = TRUE)
  if (!is.null(report$analysis)) report$analysis <- .analysis_list_in(report$analysis, who)
  # (a report's template: as a file writes it; its old forms stop)
  if (is.character(report$template) && length(report$template) == 1L) {
    .old_form_stop("template_preset", who, was = sprintf("`template: %s`", report$template))
  }
  if (is.list(report$template)) .tpl_yaml_old_args(report$template, who)
  template <- .tpl_name_in(template %||% report$template$name, who)
  if (is.null(template)) stop(who, ": the report names no template (template: name:).", call. = FALSE)
  study_dir <- attr(study, "study_dir")
  # (the definition: its `extends:` chain in its series folder, folded
  # root -> leaf, R/tpl_chain.R)
  def <- .tpl_def(template, study_dir)
  # (reading is lenient; a report of a kind its template does not make stops
  # here, with the words of the check's row)
  rk <- as.character(report$kind %||% NA_character_)[1L]
  if (!is.na(rk)) {
    kr <- .tpl_kind_check_rows(def, rk, report$id %||% NA_character_, template)
    if (nrow(kr)) {
      stop(structure(class = c("tflspec_kind_mismatch", "error", "condition"),
                     list(message = sprintf("%s%s: %s", who, if (is.null(report$id)) "" else paste0(" ", report$id),
                                            kr$message[1L]), call = NULL)))
    }
  }
  chain_def <- def
  tf <- attr(def, "file")
  series <- .tr_series(template, tf, study_dir, who)
  tpl <- .series_resolve(def, series, study, template)
  .tpl_undefined_stop(def, template, who)
  .tr_no_tokens(tpl, template, who)
  torig <- attr(tpl, "origins")
  # (the report's template: as written, its tags not yet resolved: a value
  # that is none says whether the report wrote `!unset` or a `!study K`)
  raw_t <- report$template
  report <- .series_resolve(report, series, study, template, origin = "report")
  defs <- tfl_arg_defs(template = template, study_dir = study_dir)
  # (a data row the report renames, `new_id:`: what the template wrote about
  # it reads the new id, 1-10-17-3; R/tpl_chain.R)
  follow <- .data_rows_renames(report[["data"]])
  # (the defaults as the template wrote them, before the rename: a default
  # the report writes out is the template's, so it follows the rename too)
  dflt_was <- lapply(tpl$params, function(p) p$default)
  if (length(follow)) tpl <- .tpl_follow_rename(tpl, follow)

  given <- .tr_given(report$template, defs$name, template, who, kind = .tpl_kind_of(def))
  # the set parameter (the one its subjects row's `population: "{...}"`
  # names, a figure's data map's, A2-T): the report's set when it does not
  # give it (.tr_report_set(), .tpl_set_fill()); its data map is no rows
  sp <- .tpl_set_param(template, study_dir)
  if (is.na(sp)) sp <- .tr_map_set_param(tpl, defs$name)
  rs <- if (is.na(sp)) list(data = report[["data"]], given = given) else
    .tr_report_set(report, given, sp, template, who)
  report$data <- rs$data
  given <- rs$given
  list(report = report, study = study, template = template, study_dir = study_dir, chain_def = chain_def, series = series, tpl = tpl, torig = torig, raw_t = raw_t, defs = defs, follow = follow, dflt_was = dflt_was, given = given, sp = sp)
}

# tfl_template_resolve()'s body, the report fold (PR-3b, R/tpl_report_fold.R):
# the chain's pages folded root -> leaf, styles too (P1), with where each
# band, line and key came from (P13, attribute "from"); the report's
# analysis rows merged by id (P7) and its cards folded as a last definition
# named "report" (P6); a report's data map is its own data when the
# template fills no analysis set from it, and its `common: population`
# stays then; the report's other keys kept.
.tr_resolve <- function(report, template = NULL, study = NULL) {
  who <- "tfl_template_resolve()"
  pp <- .tr_prepare(report, template, study, who)
  report <- pp$report
  study <- pp$study
  template <- pp$template
  study_dir <- pp$study_dir
  # (the study's ARD methods and statistics in use for all that follows, as
  # they were in .tr_prepare())
  old <- .study_catalogs_use(study_dir)
  if (length(old)) on.exit(.ctx_set(old), add = TRUE)
  chain_def <- pp$chain_def
  series <- pp$series
  tpl <- pp$tpl
  torig <- pp$torig
  raw_t <- pp$raw_t
  defs <- pp$defs
  follow <- pp$follow
  dflt_was <- pp$dflt_was
  given <- pp$given
  sp <- pp$sp
  # (the derived names' values stand as made, while the rows are filled)
  was_derived <- .tr_state$derived
  on.exit(.tr_state$derived <- was_derived, add = TRUE)
  .tr_state$derived <- names(tpl$derive)
  pe <- .tr_params_env(tpl, report, defs, given, follow, raw_t, torig, dflt_was, template, who,
                       study, chain_def)
  env <- pe$env
  args_env <- pe$args_env
  origins <- pe$origins
  display <- pe$display
  # `when:` on the template's data rows, analysis items and content cards
  # and on the report's own cards: read once the params and derive: are set,
  # before anything is filled; an item whose condition fails is not placed
  # (listed in "not_placed"), `when:` is taken off the rest (R/tpl_when.R)
  wh <- .tr_when_apply(tpl, report, env, defs, template, report$id)
  tpl <- wh$tpl
  report <- wh$report

  # data: rows -- the template's, the report's merged in by id key by key
  # (a report row with `code:` makes the whole data: it replaces the
  # template's row of its id; `!unset {id: x}` removes the row x: the one
  # row merge of R/tpl_chain.R, .rows_over()), then filled in
  # (a figure's data written as its steps, `data: {source, steps}` as a
  # report SPEC writes it, is filled in as it is; a report's rows have no
  # place in it)
  if (is.list(tpl$data) && !is.null(names(tpl$data)) && length(report$data)) {
    stop(who, ": ", template, "'s data are its steps (data: steps:); a report adds no data rows to them.",
         call. = FALSE)
  }
  rows <- tpl$data %||% list()
  renamed <- character()
  if (length(report$data)) {
    rid <- vapply(rows, function(e) as.character(unlist(e[["id"]]) %||% NA_character_)[1L], "")
    r <- .rows_over(rows, report$data, "report", from = stats::setNames(rep(sub("^.*/", "", template), length(rid)), rid),
                    where = paste0(report$id %||% "the report", ": data"), rename = TRUE,
                    needs = "from")
    rows <- r$rows
    renamed <- r$renamed
  }
  # (the owner of a step, kept on it for the written program's comment: done)
  rows <- .rows_strip_owner(rows)
  .tr_when_rows_stop(rows, template)
  raw_rows <- rows
  # (each row filled as a map: a key filled with no value -- nothing, or
  # `!unset` -- is no key.  A figure's data map is one such map, filled
  # whole: its `population: "{population}"` with no set is no set)
  fill_row <- function(r) {
    r <- .tr_fill(r, env, in_rows = TRUE)
    if (is.list(r)) r <- r[!vapply(r, function(v) is.null(v) || inherits(v, "tfl_unset"), NA)]
    .data_row_in(r)
  }
  rows <- if (!is.null(names(rows))) fill_row(rows) else lapply(rows, fill_row)
  rows <- .tr_den_keep(rows, env, defs$name)
  rows <- .data_rows_subjects_follow(rows, renamed)
  .tr_rows_data(env, tpl$params, rows, renamed, template, who)
  # (a row after those it reads: a listing prints the last one)
  rows <- .data_rows_ordered(rows)
  # (a report's `then:` that takes away a column the template's step needs)
  .rows_then_check(rows, paste0(report$id %||% "the report", ": data"))

  items <- list()
  an_rows <- tpl$analysis %||% list()
  own_an <- if (is.list(report$analysis)) report$analysis[["analyses"]]
  if (length(own_an)) {
    .tr_own_name_stop(an_rows, own_an, report$id %||% "the report")
    an_rows <- .rows_over(an_rows, own_an, "report",
                          where = paste0(report$id %||% "the report", ": analysis"),
                          needs = c("method", "data", "variables"))$rows
  }
  for (it in an_rows) {
    items <- c(items, .tr_item(it, env, template))
  }
  # a denominator that is an item (BIGN, canon 23a41ff): that item's data
  ids <- vapply(items, function(a) a$id %||% NA_character_, "")
  for (i in seq_along(items)) {
    dn <- items[[i]]$denominator
    if (is.character(dn) && length(dn) == 1L && dn %in% ids) {
      items[[i]]$denominator <- items[[match(dn, ids)]]$data
    }
  }
  # a data row whose dataset is an argument left empty: needed when an
  # analysis reads it, else not placed (SR0956)
  fr <- .tr_from_needed(raw_rows, rows, items, defs$name, template)
  rows <- fr$rows
  items <- fr$items
  # a figure's analyses read the report's data rows as their analysis data;
  # the kind: the report's, else its template's one kind (R/tpl_chain.R,
  # inst/spec/kinds.yml), else a table -- the chain's definition (`def` is
  # the params' loop's by now)
  kind <- report$kind %||% .tpl_kind_of(chain_def)

  # (labels and value_labels are one plan_labels: a later plan_labels
  # replaces an entry of the same name whole, a heading would be lost;
  # a value_labels entry may be a reference to a study list,
  # !r study$codelists$X, as demog's default)
  cenv <- env
  if ("value_labels" %in% names(env)) {
    keys <- .tr_plan_keys(.tr_cards_drop(.tr_fill(tpl$content %||% list(), env)))
    cenv["labels"] <- list(.tr_merge_labels(env$labels, env$value_labels, template, keys))
  }
  content <- .tr_cards_drop(.tr_fill(tpl$content %||% list(), cenv))
  # (the plan_labels items as one; a reference to a study list for a column
  # no analysis reads left out: its variables, its by and its calls' by --
  # the columns its ARD has)
  cols <- unique(as.character(unlist(lapply(items, function(a) {
    c(a$variables, a$by, lapply(if (is.list(a$ards)) a$ards, function(x) if (is.list(x)) x$by))
  }))))
  # (a report's card with an `id:` -- one that replaces or takes away a card of
  # the template, a plan_labels card among them -- goes over the template's
  # cards before the plan_labels cards are joined as one; its other cards
  # after, as before.  A report with no content of its own, or an empty one
  # (a tfl_output's), leaves the template's cards, a script too, as they are)
  rc <- report$content
  by_id <- is.list(rc) && !is.object(rc) && is.null(names(rc)) && length(rc)
  early <- if (by_id) !is.na(.tpl_card_ids(rc)) else FALSE
  if (by_id && any(early)) content <- .cards_over(content, rc[early], "report")$cards
  content <- .tr_labels_join(content, cols)
  # (a variable's heading under `variable`, as every path writes it)
  content <- .tr_labels_args(content)
  if (length(rc)) {
    late <- if (by_id) rc[!early] else rc
    if (length(late) || !by_id) content <- .cards_over(content, late, "report")$cards
  }
  # (a `!fixed` value a later card sets again: said)
  .tr_fixed_cards_warn(c(attr(chain_def, "content_layers"), list(rc)),
                       names(Filter(function(d) is.list(d) && isTRUE(attr(d$default, "fixed")),
                                    tpl$params %||% list())),
                       template, who)
  # the page: the template's `page:` (the defaults) under the report's,
  # which changes only what it writes (.page_over(): a call's arguments by
  # name, a band's lines by number, a line's cells); `!unset` stays a marker
  # for the final resolve over the page settings (.page_resolve())
  tpl_page <- .tr_fill(tpl$page %||% list(), env)
  page <- .page_over(tpl_page %||% list(), report$page)
  page_from <- .page_from_over(attr(chain_def, "from")$page, report$page, "report")

  # (a figure's data rows are its analysis data, with analyses or without:
  # a card chain reads them by id, f_km's adtte_sub)
  fig_rows <- identical(kind, "figure") && length(rows) && is.null(names(rows))
  y <- list(id = report$id, kind = kind,
            label = report$label,
            data = rows,
            analysis = if (length(items) || fig_rows) c(if (fig_rows) list(analysis_data = rows),
                                                        if (length(items)) list(analyses = items)),
            codelists = report$codelists, content = content, tokens = report$tokens,
            page = page)
  # (a figure's own analysis data over its data rows; the report's other
  # keys kept)
  an <- if (is.list(report$analysis) && !is.null(names(report$analysis))) report$analysis else list()
  an$analyses <- if (length(items)) items
  if (fig_rows) {
    an$analysis_data <- .rows_over(rows, an$analysis_data, "report")$rows
  }
  y$analysis <- if (length(an)) an
  rest <- setdiff(names(report), c(names(y), "template"))
  y <- c(y, report[rest])
  y <- y[!vapply(y, is.null, NA)]
  out <- .output_from_list(y, template = FALSE)
  attr(out, "template") <- template
  # (the data rows the report renamed, old id by new id: the check says it)
  if (length(renamed)) attr(out, "renamed") <- stats::setNames(names(renamed), unname(renamed))
  attr(out, "args") <- args_env
  if (length(display)) attr(out, "cl_display") <- display
  # (the header's facts, R/col_header.R: the column variables it must name,
  # the columns it must have a cell on, the columns that are not on the page)
  ch <- .tr_col_header_info(env, "col_header" %in% names(given))
  if (!is.null(ch)) attr(out, "col_header") <- ch
  # (a figure's chain's figure style, the tables that differ from tflspec's
  # catalog: its program sets them for its content call, R/fig_series_code.R)
  fs <- .tpl_fig_style_diff(tpl$figure_style)
  if (length(fs)) attr(out, "figure_style") <- fs
  # (its series: the one whose styles its `style:` names)
  attr(out, "series") <- sub("/.*$", "", template)
  attr(out, "origins") <- origins
  # (the items `when:` left out: kind, layer, id, position, fn, reason; and
  # every item that carried a `when:`, placed or not, with `placed`)
  attr(out, "not_placed") <- wh$not_placed
  attr(out, "conditions") <- wh$conditions
  # (the template's page layer, for tfl_page_origins(): what its own
  # definitions set, attr(, "from")$page; its style's -- the chain up to
  # its kind's style, standard_<kind> -- is the style layer's)
  attr(out, "page_template") <- .page_from_drop(tpl_page, attr(chain_def, "from")$page,
                                                .chain_styles(chain_def))
  attr(out, "from") <- list(page = page_from)
  out
}

# A template holds no tokens (a report's are its top-level `tokens:`, canon
# d492a69): a `tokens:` key of the template stops, and `page: tokens:` is the
# old form
.tr_no_tokens <- function(tpl, template, who) {
  if ("tokens" %in% names(tpl)) {
    stop(who, ": ", template, ": `tokens` is not a key of a template (a template holds no ",
         "tokens): give them in the report's top-level `tokens:`, the study's or options.yml's.",
         call. = FALSE)
  }
  if (is.list(tpl$page) && "tokens" %in% names(tpl$page)) {
    .old_form_stop("report_page_tokens", paste0(who, ": ", template))
  }
  invisible()
}

# The template's arguments as the resolver has them, the report's values
# over the template's defaults (typed and range-checked), then the computed
# values (`derive:`) and the template's checks: `env`, the arguments' values;
# `args_env`, the arguments before the computed values; `origins`.  The
# resolver's own step and the data card's map (R/tpl_data_fields.R) read the
# same one.
.tr_params_env <- function(tpl, report, defs, given, follow, raw_t, torig, dflt_was, template, who,
                           study, chain_def, strict = TRUE) {
  env <- list()
  origins <- character()
  removed <- character()
  missing <- character()
  # the arguments the report changes: given, and not the default written out
  # (SR1297) -- a default a report writes acts as one left out
  changed <- character()
  dflt <- lapply(tpl$params, function(p) p$default)
  # (each argument one step: a soft call, strict = FALSE, takes a stop of one
  # as that argument's problem and goes on to the next)
  one_param <- function(i) {
    p <- defs$name[[i]]
    def <- tpl$params[[p]]$default
    if (p %in% names(given)) {
      if (isTRUE(attr(def, "fixed"))) {
        stop(who, ": ", template, "'s ", p, " is fixed (!fixed); a report cannot change it.",
             call. = FALSE)
      }
      val <- .tr_typed_value(given[[p]], defs$type[[i]], p, "the report", template, who)
      # none for an optional argument whose `unset: stop` says the template
      # needs a value (canon 1.20): it stops here, naming it, for every
      # template -- not later in a step or a call that lacks it.  A
      # required argument keeps the required message below.
      if (inherits(val, "tfl_unset") && identical(defs$unset[[i]], "stop") &&
          !isTRUE(defs$required[[i]])) {
        .tr_unset_stop(p, .tr_raw_given(raw_t, p), def, template, who)
      }
      # a map argument's default, the series' (!series K), the study's
      # (!study K, with or without a fallback) or the template's own map:
      # the report's names over that map, the rest as the default has them
      # (canon e023312; SR0086)
      if (.tr_map_over_default(defs, i) && .tr_is_map(val)) {
        # (formats: a set the report names takes the place of the
        # standard's keys it covers, R/format_sets.R)
        if (identical(p, "formats")) def <- .fmtset_over(def, val)
        val <- .tr_merge_map(def, val)
      }
      if (length(follow) && .tr_same_value(val, dflt_was[[p]])) {
        # (the default written out, SR1297: as left out, so it reads the new id, SR1361)
        val <- .tpl_follow_rename(val, follow)
      }
      if (!.tr_same_value(val, dflt[[p]])) changed <<- c(changed, p)
      o <- "report"
    } else {
      o <- .tr_origin(torig, paste0("params.", p, ".default"))
      val <- .tr_typed_value(.tpl_follow_rename(def, follow), defs$type[[i]], p,
                             if (identical(o, "report")) "the report" else o, template, who)
    }
    if (inherits(val, "tfl_unset")) {
      val <- NULL
      removed <<- c(removed, p)
    }
    # (an argument that takes a condition: written as a map of variable and
    # value, it is the R condition from here on, so `{where}` holds R text)
    if (!is.null(val) && "input" %in% names(defs) && identical(defs$input[[i]], "condition")) {
      val <- .where_arg_value(val, paste0(who, ", ", template, "'s ", p))
    }
    # (a table's column of conditions, t_event's events: each row's cell the same)
    if (is.list(val) && is.null(names(val)) && "input" %in% names(defs) && identical(defs$input[[i]], "table")) {
      cc <- tpl$params[[p]][["columns"]]
      for (cn in names(cc)[vapply(cc, function(z) is.list(z) && identical(z[["input"]], "condition"), NA)]) {
        for (j in seq_along(val)) {
          if (is.list(val[[j]]) && !is.null(val[[j]][[cn]])) {
            val[[j]][cn] <- list(.where_arg_value(val[[j]][[cn]], paste0(who, ", ", template, "'s ", p, ", row ", j, ", ", cn)))
          }
        }
      }
    }
    if (!is.null(val)) attr(val, "fixed") <- attr(val, "origin") <- attr(val, "origins") <- NULL
    # (a pick that takes a value of its own beside its listed words -- free, not an enum -- is not
    # held to the list: min_pct_in's group name)
    own_ok <- isTRUE(defs$free[[i]]) && !startsWith(defs$type[[i]] %||% "", "enum[")
    .tr_one_value(val, defs$type[[i]], if (!own_ok) defs$values[[i]], p, o, template, who)
    # (a number outside min: / max: of the definition, 1-8-18)
    .tr_range_value(val, defs$min[i], defs$max[i], p, o, template, who)
    .tr_rows_enum(val, tpl$params[[p]][["columns"]], p, o, template, who,
                  an_ids = vapply(Filter(function(a) is.null(a$conditions), tpl$analysis %||% list()),
                                  function(a) as.character(a$id %||% NA_character_), ""))
    # (a default `[]` the report writes out is the template's)
    .tr_list_value(val, defs$type[[i]], p, if (p %in% changed) o else "template", template, who)
    if (is.null(val) && isTRUE(defs$required[[i]])) missing <<- c(missing, p)
    env[p] <<- list(val)
    origins[[p]] <<- o
  }
  bad <- list()
  for (i in seq_len(nrow(defs))) {
    if (strict) {
      one_param(i)
    } else {
      tryCatch(one_param(i), error = function(e) {
        p <- defs$name[[i]]
        bad[[p]] <<- conditionMessage(e)
        env[p] <<- list(NULL)
        origins[[p]] <<- "report"
      })
    }
  }
  # (what `given:` and the rules below ask: the arguments the report changes)
  asked <- origins
  asked[setdiff(names(given), changed)] <- "template"
  if (strict) {
    .tr_word_map_names(defs, env, template, who)
    if (length(missing)) {
      # (one missing argument whose definition says what to give, `missing:`
      # -- "{by}" filled in from the arguments before it: that text, naming
      # the argument, e.g. f_forest_hr's ref, SR1390)
      say <- if (length(missing) == 1L) as.character(tpl$params[[missing]][["missing"]] %||% "")[1L] else ""
      if (nzchar(say)) {
        for (k in names(env)) {
          v <- env[[k]]
          if (length(v) && is.atomic(v)) say <- gsub(paste0("{", k, "}"), paste(v, collapse = ", "), say, fixed = TRUE)
        }
        .tpl_args_missing_stop(paste0(who, ": ", template, " needs ", missing, ": ", say), template, missing)
      }
      .tpl_args_missing_stop(paste0(who, ": ", template, " needs ", paste(missing, collapse = ", "),
                                    " (required: the report gives no value and the template no default)."),
                             template, missing)
    }
    .tr_param_pairs(defs, env, changed, template, who,
                    .tpl_asked_params(tpl[c("derive", "check", "data", "analysis", "content")]))
    # a figure's content function: its rules on its params' values, the same
    # the function reads (.fig_content_table() `check`), here before a program
    fig <- tryCatch(.fig_content_card(list(id = template, content = tpl[["content"]]))$name,
                    error = function(e) NULL)
    .tr_fig_check(fig, env, template, who)

    # (a standard's variable set for a variable the report does not use: not read)
    if (!is.null(env[["formats"]])) {
      env["formats"] <- list(.fmtset_std_prune(env[["formats"]], .tr_changed_names(given$formats, dflt$formats),
                                               env[setdiff(names(env), "formats")]))
    }
    # (a header's cells the report gives, col_header: their {name}s of the
    # template's arguments filled, as the written-out default's span: "{by}")
    for (p in defs$name[.tr_is_header_cells(defs$type) & defs$name %in% changed]) {
      env[p] <- list(.tr_fill(env[[p]], env[setdiff(names(env), p)]))
    }
    .tr_header_cells(env, defs, given, template, who)
  }
  args_env <- env
  labels <- attr(study, "variable_labels")
  attr(env, "removed") <- removed
  attr(env, "codelists") <- .tr_codelists_over(report$codelists, attr(study, "codelists"))
  # (a figure's groups' colours, shapes and line types of the code lists,
  # R/codelist_display.R: before derive:, which asks whether they are given)
  by <- if ("by" %in% defs$name && identical(.tpl_kind_of(def = chain_def), "figure")) as.character(unlist(env$by))
  display <- if (length(by) == 1L) .cl_display(by, report$codelists, attr(study, "codelists"))
  if (length(display)) {
    env <- .cl_display_args(env, defs$name, tpl$derive, display)
    display <- stats::setNames(list(display), by)
  }
  env <- .tr_derive(tpl$derive, env, defs$name, template, asked, labels, reach = .tpl_reach_core(list(tpl)),
                    soft = !strict)
  if (strict) {
    .tr_check(tpl$check, env, defs$name, asked, template, who, labels,
              unset = attr(chain_def, "removed"))
    .tr_check_header_fit(env, given, template, who, dflt[["col_header"]])
  }
  list(env = env, args_env = args_env, origins = origins, labels = labels,
       missing = missing, problems = c(bad, attr(env, "bad")), display = display)
}

# The percentages' denominator a report's data row of one row a subject and
# parameter (`distinct: [USUBJID, PARAMCD]`, the subjects tested, CANON-6):
# cards counts a denominator by every column of the call's by it has, so
# the row keeps its distinct columns and the groups (`by`) only -- not the
# category the row's record has (ANRIND), which would make each cell's N its
# own category's.  Written as the row's `keep:`, when the row gives none.
.tr_den_keep <- function(rows, env, params) {
  if (!all(c("col_header_n_data", "denominator", "by") %in% params)) return(rows)
  den <- env$denominator
  if (!is.character(den) || length(den) != 1L || !is.null(names(rows))) return(rows)
  k <- match(den, vapply(rows, function(e) as.character(e$id %||% NA_character_), ""))
  if (is.na(k)) return(rows)
  r <- rows[[k]]
  dis <- as.character(unlist(r$distinct))
  if (!length(dis) || !is.null(r$keep) || !is.null(r$code)) return(rows)
  rows[[k]]$keep <- unique(c(dis, as.character(unlist(env$by))))
  rows
}

# A data row whose `from` is an argument (`from: "{from}"`) left empty
# (SR0956): when an analysis reads it -- an item's `data` (not when each of
# its condition rows names its own, SR0944), a condition row's `data`, a
# denominator, or a row made from it -- the argument is missing (the error
# of a required argument, naming it); else the row is not placed, and an
# item whose condition rows all name their own data takes the first one's
# as its `data`.  `raw`: the rows before they were filled.
.tr_from_needed <- function(raw, rows, items, params, template) {
  out <- list(rows = rows, items = items)
  if (!length(rows) || !is.null(names(rows))) return(out)
  rid <- function(e) as.character(e$id %||% NA_character_)[1L]
  ids <- vapply(rows, rid, "")
  arg_of <- function(e) {
    f <- e$from
    if (!is.character(f) || length(f) != 1L || !grepl(paste0("^", .tr_ref_re, "$"), f, perl = TRUE)) return(NA_character_)
    nm <- sub(paste0("^", .tr_ref_re, "$"), "\\1", f, perl = TRUE)
    if (nm %in% params) nm else NA_character_
  }
  raw_arg <- stats::setNames(vapply(raw, arg_of, ""), vapply(raw, rid, ""))
  empty <- ids[vapply(rows, function(e) is.null(e$from), NA) & !is.na(raw_arg[ids])]
  if (!length(empty)) return(out)
  # what the items read, their own data only when a row runs on it
  cond_data <- function(it) {
    cd <- it$conditions
    if (!is.data.frame(cd) || !"data" %in% names(cd)) return(NULL)
    v <- as.character(unlist(cd$data))
    v[is.na(v) | !nzchar(v)] <- NA_character_
    v
  }
  read <- unique(unlist(lapply(items, function(it) {
    v <- cond_data(it)
    d <- as.character(unlist(it$data))
    dn <- if (is.character(it$denominator)) it$denominator
    c(if (is.null(v) || anyNA(v)) d, stats::na.omit(v), dn)
  })))
  repeat {
    k <- match(read, ids)
    more <- unlist(lapply(rows[k[!is.na(k)]], function(e)
      c(as.character(unlist(e$subjects_in)), as.character(unlist(e$from)),
        unlist(lapply(.join_parts(e[["join"]]), function(j) j$data)))))
    new <- setdiff(intersect(more, ids), read)
    if (!length(new)) break
    read <- c(read, new)
  }
  for (id in empty) {
    p <- raw_arg[[id]]
    if (id %in% read) {
      .tpl_args_missing_stop(sprintf(
        "template %s: a row reads the data row %s, whose dataset is the argument %s; give %s.",
        template, id, p, p), template, p)
    }
  }
  out$rows <- rows[!ids %in% empty]
  out$items <- lapply(items, function(it) {
    d <- as.character(unlist(it$data))
    v <- cond_data(it)
    if (length(d) == 1L && d %in% empty && length(v) && !anyNA(v)) it$data <- v[1L]
    it
  })
  out
}

# The template's derive: names, in order, each one operation of
# .tr_derive_ops on filled values (its options .tr_derive_opts); added to
# `env` after the arguments, so later entries and the template's sections
# read them as "{name}".  Nothing (NULL) stays a name whose value is nothing.
.tr_derive_ops <- list(value = character(), "if" = c("then", "else", "is", "has"), last = character(),
                       but_last = character(), first = character(), rest = character(),
                       join = "sep", keys = "prefix", each = c("to", "from"),
                       pairs = c("key", "value", "indent"), given = character(), tokens = character(),
                       unique = character(), wrap = "width",
                       pick = c("from", "else"), label = character(), percent = character(),
                       codelist = "without", codelabel = c("of", "rows"), header = c("auto", "fit_keys", "fit_must"))

# (`labels`: the study's variable labels, .tr_study()'s, that `label:` reads)
.tr_derive <- function(derive, env, params, template, origins = character(), labels = NULL, reach = character(),
                       soft = FALSE) {
  if (is.null(derive)) return(env)
  where <- sprintf("template %s: derive:", template)
  if (!is.list(derive) || is.null(names(derive)) || !all(nzchar(names(derive)))) {
    stop(where, " is a map, a name to one operation.", call. = FALSE)
  }
  bad <- list()
  for (nm in names(derive)) {
    if (nm %in% params) {
      stop(where, " ", nm, " is an argument's name; a derived value takes a name of its own.",
           call. = FALSE)
    }
    env[nm] <- list(if (soft) {
      tryCatch(.tr_derive_one(derive[[nm]], env, paste0(where, " ", nm), params, origins, labels,
                              r = nm %in% reach),
               error = function(e) {
                 bad[[nm]] <<- conditionMessage(e)
                 NULL
               })
    } else {
      .tr_derive_one(derive[[nm]], env, paste0(where, " ", nm), params, origins, labels,
                     r = nm %in% reach)
    })
  }
  if (soft) attr(env, "bad") <- bad
  env
}

# The template's check: list, in order, after derive: -- each item
# {fail: <one derive operation>, message: text}; a fail value that is
# something stops with the filled message.
.tr_check <- function(check, env, params, origins, template, who, labels = NULL,
                      unset = character()) {
  if (is.null(check)) return(invisible(NULL))
  where <- sprintf("template %s: check:", template)
  ok <- is.list(check) && is.null(names(check))
  if (!ok) stop(where, " is a list of items, each {fail: <operation>, message: text}.", call. = FALSE)
  for (i in seq_along(check)) {
    it <- check[[i]]
    at <- paste0(where, " item ", i)
    if (!is.list(it) || is.null(names(it))) {
      stop(at, " is a map with fail: and message:.", call. = FALSE)
    }
    bad <- setdiff(names(it), c("fail", "message", "args", "marks"))
    if (length(bad)) {
      stop(at, ": ", paste(bad, collapse = ", "), " is not a key of a check item (its keys: fail, ",
           "message, args, marks).", call. = FALSE)
    }
    marks <- unlist(it[["marks"]], use.names = FALSE)
    if (!is.null(it[["marks"]]) && (!is.character(marks) || !length(marks))) {
      stop(at, ": marks lists the template's params a screen marks when the rule stops ",
           "(the one to change first, the missing one after it).", call. = FALSE)
    }
    bad <- setdiff(marks, c(params, unset))
    if (length(bad)) {
      stop(at, ": marks names ", paste(bad, collapse = ", "), ", which ",
           if (length(bad) > 1L) "are not params" else "is not a param",
           " of the template (its params: ", paste(params, collapse = ", "), ").", call. = FALSE)
    }
    marks <- intersect(marks, params)
    args <- unlist(it[["args"]], use.names = FALSE)
    if (!is.null(it[["args"]]) && (!is.character(args) || !length(args))) {
      stop(at, ": args lists the template's params the rule asks for (one of them is enough).",
           call. = FALSE)
    }
    # (a name that is no param of the template stops; a template that
    # extends this one and unsets a param: the rule asks for the ones it
    # still has)
    bad <- setdiff(args, c(params, unset))
    if (length(bad)) {
      stop(at, ": args names ", paste(bad, collapse = ", "), ", which ",
           if (length(bad) > 1L) "are not params" else "is not a param",
           " of the template (its params: ", paste(params, collapse = ", "), ").", call. = FALSE)
    }
    args <- intersect(args, params)
    miss <- setdiff(c("fail", "message"), names(it))
    if (length(miss)) stop(at, " needs ", paste(miss, collapse = ", "), ".", call. = FALSE)
    if (!is.character(it$message) || length(it$message) != 1L) {
      stop(at, ": message is one text.", call. = FALSE)
    }
    x <- .tr_derive_one(it$fail, env, paste0(at, " fail"), params, origins, labels)
    if (.tr_is_something(x)) {
      text <- .tr_fill(it$message, env)
      msg <- paste0(who, ": ", template, ": ", text)
      # (`args`: the arguments the rule asks for, one of them enough.  All of
      # them empty: the error a GUI reads as a note to fill one in, as a
      # required argument's.  One filled in: the rule refuses what is there,
      # and its message says why)
      empty <- !vapply(args, function(a) .tr_is_something(env[[a]]), NA)
      if (length(args) && all(empty)) .tpl_args_missing_stop(msg, template, args, any = TRUE)
      # (the fields a screen marks: the rule's marks:, else its args:)
      .tpl_refused_stop(msg, template, if (length(marks)) marks else args, text)
    }
  }
  invisible(NULL)
}

# A `!fixed` value that a later card sets again: a card whose argument
# writes "{p}" for a param p whose default is `!fixed`, and a card after it
# (of a definition later in the chain, or the report's own) of the same
# function that sets the same argument -- the later card's value is the one
# used, so it is said (a warning).  `layers`: the cards of each definition,
# root first, then the report's.
.tr_fixed_cards_warn <- function(layers, fixed, template, who) {
  if (!length(fixed)) return(invisible())
  is_cards <- function(l) is.list(l) && !is.object(l) && is.null(names(l))
  cards <- unlist(lapply(layers, function(l) if (is_cards(l)) l), recursive = FALSE)
  if (length(cards) < 2L) return(invisible())
  fns <- vapply(cards, function(card) {
    fn <- .tpl_card_fn(card)
    if (is.na(fn)) NA_character_ else .schema_fn_name(fn)
  }, "")
  args_of <- function(card) {
    a <- card[[.tpl_card_fn(card)]]
    if (is.list(a) && !is.object(a) && !is.null(names(a))) a else list()
  }
  text_of <- function(v) tryCatch(as.character(unlist(v, use.names = FALSE)), error = function(e) character())
  for (i in seq_along(cards)) {
    if (is.na(fns[i])) next
    a <- args_of(cards[[i]])
    for (nm in names(a)) {
      txt <- text_of(a[[nm]])
      hit <- fixed[vapply(fixed, function(p) any(grepl(paste0("{", p, "}"), txt, fixed = TRUE)), NA)]
      if (!length(hit)) next
      later <- which(seq_along(cards) > i & fns %in% fns[i])
      if (any(vapply(later, function(j) nm %in% names(args_of(cards[[j]])), NA))) {
        warning(who, ": ", template, ": a later ", fns[i], " card sets ", nm, ", which the fixed ",
                "value (!fixed) of ", paste(hit, collapse = ", "), " gives; the later card's value is used.",
                call. = FALSE)
      }
    }
  }
  invisible()
}

.tr_derive_one <- function(d, env, where, params = names(env), origins = character(), labels = NULL, r = FALSE) {
  ops <- names(.tr_derive_ops)
  op <- if (is.list(d) && !is.null(names(d))) intersect(names(d), ops) else character()
  # (an operation's option named as another operation, pairs' value: the
  # option)
  if (length(op) > 1L) {
    opt <- unlist(.tr_derive_ops[op])
    op <- op[!op %in% opt]
  }
  if (length(op) != 1L) {
    stop(where, ": write one operation, {op: value}; the operations are ",
         paste(ops, collapse = ", "), ".", call. = FALSE)
  }
  bad <- setdiff(names(d), c(op, .tr_derive_ops[[op]]))
  if (length(bad)) {
    ok <- .tr_derive_ops[[op]]
    stop(where, ": ", op, " takes no ", paste(bad, collapse = ", "),
         if (length(ok)) paste0(" (its options: ", paste(ok, collapse = ", "), ")"), ".", call. = FALSE)
  }
  if (op == "given") return(.tr_derive_given(d$given, params, origins, where))
  # (a derived name that stands in R: the text of its strings is held by escaping)
  x <- .tr_fill(d[[op]], env, r = r && !identical(op, "if"))
  n <- length(x)
  switch(op,
    value = x,
    "if" = .tr_fill(if (.tr_derive_test(x, if (!is.null(d$has)) { d$has <- .tr_fill(d$has, env); d } else d)) d$then else d[["else"]], env, r = r),
    last = if (n) x[[n]],
    but_last = if (n > 1L) x[-n],
    first = if (n) x[[1L]],
    rest = if (n > 1L) x[-1L],
    join = if (n) {
      sep <- .tr_option(d$sep, ", ")
      v <- as.character(unlist(x))
      # (a separator with a quote in it, '", "', joins the texts of a string list
      # written inside quotes: what is in each text is held)
      if (grepl("\"", sep, fixed = TRUE)) v <- .r_text_escape(v, "dq")
      paste(v, collapse = sep)
    },
    keys = if (n) stats::setNames(as.list(x), paste0(.tr_option(d$prefix, ""), seq_len(n))),
    each = if (n) .tr_derive_each(x, d$to, env, where, .tr_each_from(d$from, env, where), r = r),
    pairs = if (n) .tr_derive_pairs(x, d, where),
    tokens = .tr_derive_tokens(x),
    unique = if (n) {
      v <- unique(as.character(unlist(x, use.names = FALSE)))
      v <- v[!is.na(v) & nzchar(v)]
      if (length(v)) v
    },
    wrap = if (n) .fig_wrap_title(x, .tr_fill(d$width, env)),
    pick = if (n) .tr_derive_pick(x, .tr_fill(d$from, env), .tr_fill(d[["else"]], env)),
    label = if (n) .tr_derive_pick(x, as.list(labels), NULL),
    percent = if (n) .tr_derive_percent(x, where),
    codelist = if (n) .tr_derive_codelist(x, .tr_fill(d$without, env), attr(env, "codelists")),
    codelabel = if (n) .tr_derive_codelabel(x, .tr_fill(d$of, env), .tr_fill(d$rows, env), attr(env, "codelists")),
    header = .ch_use(if ("col_header" %in% attr(env, "removed")) tfl_unset() else x, .tr_fill(d$auto, env), .tr_fill(d$fit_keys, env), .tr_fill(d$fit_must, env),
                     "report" %in% origins[["col_header"]])$cells)
}

# `pick:` -- the text of each name of the list x in the map `from`, else in
# the map `other`, else the name itself; one plain text in place of a map
# holds for every name
.tr_derive_pick <- function(x, from, other) {
  every <- function(m) if (is.character(m) && length(m) == 1L && is.null(names(m))) {
    stats::setNames(rep(list(m), length(unlist(x))), as.character(unlist(x)))
  } else m
  from <- every(from)
  other <- every(other)
  vapply(as.character(unlist(x, use.names = FALSE)), function(k) {
    as.character(unlist(from[[k]] %||% other[[k]] %||% k))[1L]
  }, "", USE.NAMES = FALSE)
}

# The code lists a derive reads: the report's own, as rows `value`, `label`.  A
# list the report writes as its codes (`value:` rows) is its own; one it
# names but writes as a reference is the study's, which it applies to its
# data.  A study's list the report does not name is not read: the groups of
# a table are the data's, in the order and under the names the report's own
# list gives them.
.tr_codelists_over <- function(report_cl, study_cl) {
  report_cl <- report_cl %||% list()
  own <- vapply(report_cl, function(cl) is.list(cl) && any(vapply(cl, function(e) is.list(e) && !is.null(e$value), NA)), NA)
  out <- report_cl[own]
  for (nm in intersect(setdiff(names(report_cl), names(out)), names(study_cl))) {
    x <- study_cl[[nm]]
    codes <- .study_list_codes(x)
    labs <- if (!is.null(names(x))) as.character(unname(x)) else codes
    out[[nm]] <- lapply(seq_along(codes), function(i) list(value = codes[i], label = labs[i]))
  }
  out
}

# `codelist:` -- the values of the report's code list of the variable `x`, in
# its order, `without:` some of them; nothing when the report gives no such list
.tr_derive_codelist <- function(x, without, codelists) {
  cl <- codelists[[as.character(unlist(x))[1L]]]
  v <- as.character(unlist(lapply(cl, function(e) if (is.list(e)) e$value else e), use.names = FALSE))
  v <- setdiff(v[!is.na(v) & nzchar(v)], as.character(unlist(without)))
  if (length(v)) v
}

# `codelabel:` -- the labels of the codes `x` in the report's code list of the
# variable `of` (a code with no label is its own); with `rows`, one row
# `item` (the code), `item_label` each, for `each:`
.tr_derive_codelabel <- function(x, of, rows, codelists) {
  v <- as.character(unlist(x, use.names = FALSE))
  cl <- codelists[[as.character(unlist(of))[1L]]]
  d <- if (is.list(cl) && all(vapply(cl, is.list, NA))) .tpl_cl_dict(cl)
  lab <- vapply(v, function(k) if (!is.null(d) && !is.na(d[k])) unname(d[k]) else k, "", USE.NAMES = FALSE)
  if (isTRUE(as.logical(unlist(rows))[1L])) {
    return(lapply(seq_along(v), function(i) list(item = v[i], item_label = lab[i])))
  }
  lab
}

# `percent:` -- a number as percent, "95" for 0.95
.tr_derive_percent <- function(x, where) {
  v <- suppressWarnings(as.numeric(unlist(x)))
  if (length(v) != 1L || is.na(v)) stop(where, ": percent is of one number.", call. = FALSE)
  .ci_pct(v)
}

# `tokens:` -- the names of the {name} / {name:format} spots in the texts of
# x (a cell template, a map of them), in order, once each; nothing for none
.tr_derive_tokens <- function(x) {
  s <- unlist(x, use.names = FALSE)
  s <- as.character(s[vapply(s, is.character, NA)])
  if (!length(s)) return(NULL)
  s <- gsub("{{", "", s, fixed = TRUE)
  m <- unlist(regmatches(s, gregexpr("\\{[A-Za-z_.][A-Za-z0-9_.]*", s)), use.names = FALSE)
  v <- unique(sub("^\\{", "", m))
  if (length(v)) v
}

# `pairs:` -- a map from a table's rows: column `key` the name, column
# `value` the value (SR0943); rows without the key are skipped, a name twice
# stops; nothing when no row gives a pair
.tr_derive_pairs <- function(x, d, where) {
  k <- .tr_option(d$key, "")
  v <- .tr_option(d$value, "")
  ind <- .tr_option(d$indent, "")
  if (!nzchar(k) || !nzchar(v)) stop(where, ": pairs takes key: and value:, a column each.", call. = FALSE)
  if (is.data.frame(x)) x <- lapply(seq_len(nrow(x)), function(i) as.list(x[i, , drop = FALSE]))
  # (a derive's list of rows beside rows made by each: -- its rows in the list, not a list in it)
  rows <- list()
  for (e in x) rows <- c(rows, if (is.list(e) && is.null(names(e)) && length(e)) e else list(e))
  out <- list()
  for (e in rows) {
    if (!is.list(e) || is.null(names(e))) {
      stop(where, ": pairs reads a table, a row a map of its columns.", call. = FALSE)
    }
    nm <- as.character(unlist(e[[k]]))
    if (length(nm) != 1L || is.na(nm) || !nzchar(nm)) next
    if (nm %in% names(out)) stop(where, ": pairs: ", k, " ", nm, " is in two rows.", call. = FALSE)
    out[nm] <- list(.tr_derive_indent(e[[v]], if (nzchar(ind)) e[[ind]], paste0(where, ": ", nm)))
  }
  out <- out[!vapply(out, is.null, NA)]
  if (length(out)) out
}

# A row's text indented `by` levels (`pairs:`'s `indent:`, SR1310): four
# non-breaking spaces a level, plan_stub()'s default
.tr_derive_indent <- function(text, by, where) {
  by <- unlist(by)
  if (is.null(text) || !length(by) || is.na(by[1L]) || !nzchar(by[1L])) return(text)
  k <- suppressWarnings(as.numeric(by))
  if (length(k) != 1L || is.na(k) || k < 0 || k != round(k)) {
    stop(where, ": indent is a whole number, 0 or more (the levels the label is indented).", call. = FALSE)
  }
  paste0(strrep("\u00a0", 4L * k), text)
}

# `each:`'s `from:` -- the first "{index}" (SR0920), a whole number; 1
# when not given
.tr_each_from <- function(v, env, where) {
  if (is.null(v)) return(1L)
  k <- suppressWarnings(as.integer(as.character(unlist(.tr_fill(v, env)))))
  if (length(k) != 1L || is.na(k)) stop(where, ": each: from: is a whole number.", call. = FALSE)
  k
}

# `given:` -- TRUE when the report itself set any of the named arguments
# (origin "report"; one written at the template's default is not set,
# SR1297), else nothing
.tr_derive_given <- function(x, params, origins, where) {
  nm <- as.character(unlist(x))
  if (!length(nm) || anyNA(nm)) stop(where, ": given takes argument names.", call. = FALSE)
  unknown <- setdiff(nm, params)
  if (length(unknown)) {
    stop(where, ": given: ", paste(unknown, collapse = ", "), " is not a param of the template.",
         call. = FALSE)
  }
  if (any(origins[nm] %in% "report")) TRUE
}

# `if:`'s test: with `is:`, x is that one value; with `has:`, the list x
# holds the value (SR0936); else x is something
.tr_derive_test <- function(x, d) {
  if (!is.null(d$has)) {
    if (!is.null(d$is)) stop("derive: if: takes is: or has:, not both.", call. = FALSE)
    return(as.character(unlist(d$has))[1L] %in% as.character(unlist(x)))
  }
  if (is.null(d$is)) return(.tr_is_something(x))
  v <- as.character(unlist(x))
  length(v) == 1L && identical(v, as.character(unlist(d$is))[1L])
}

# `each:` -- `to` filled in once an element: a row (a map) lends its
# columns, another element is "{item}"; "{index}" is its place (from 1,
# or `from:`; SR0917, SR0920).  The table's columns are the row's names
# in `to`, before an argument's of the same name (a `where` column over the
# template's `where`); a column the row leaves out is nothing.  "{item}"
# and "{index}" may not be a name already known.
.tr_derive_each <- function(x, to, env, where, from = 1L, r = FALSE) {
  is_row <- function(e) is.list(e) && !is.null(names(e))
  table_cols <- unique(unlist(lapply(x, function(e) if (is_row(e)) names(e))))
  out <- lapply(seq_along(x), function(i) {
    e <- x[[i]]
    own <- if (is_row(e)) e else list(item = e)
    if (is.null(own$index)) own$index <- as.character(from + i - 1L)
    clash <- intersect(setdiff(names(own), table_cols), names(env))
    if (length(clash)) {
      stop(where, ": each: ", paste(clash, collapse = ", "),
           " is an argument's or a derived name; an element's name takes a name of its own.",
           call. = FALSE)
    }
    cols <- union(table_cols, setdiff(.tr_spots(to), names(env)))
    own[setdiff(cols, names(own))] <- list(NULL)
    .tr_fill(to, c(env[setdiff(names(env), names(own))], own), r = r)
  })
  out <- out[!vapply(out, is.null, NA)]
  # (one text each: a vector of them, as a list of names is written)
  if (length(out) && all(vapply(out, function(v) is.character(v) && length(v) == 1L, NA))) {
    return(unlist(out))
  }
  out
}

# the "{name}" names of a value (its text, at any depth)
.tr_spots <- function(x) {
  s <- unlist(x, use.names = FALSE)
  s <- as.character(s[vapply(s, is.character, NA)])
  m <- unlist(regmatches(s, gregexpr(.tr_ref_re, s, perl = TRUE)), use.names = FALSE)
  unique(sub(paste0("^", .tr_ref_re, "$"), "\\1", m, perl = TRUE))
}

# an operation's option as one text (its default when not given)
.tr_option <- function(v, default) {
  if (is.null(v)) default else as.character(unlist(v))[1L]
}

# `if:`'s test: something, not nothing, FALSE / NA, "" or an empty list
.tr_is_something <- function(x) {
  if (is.null(x) || inherits(x, "tfl_unset") || !length(x)) return(FALSE)
  if (is.logical(x)) return(isTRUE(all(x)))
  if (is.character(x) && length(x) == 1L) return(!is.na(x) && nzchar(x))
  TRUE
}

# The study as a list: a list as given, study.yml, or a folder that holds
# it.  Read from a file or a folder, it has attribute "study_dir" (the
# study folder: the series are read from its copies), "figure_style"
# (its spec/defaults.yml `figure_style:`, which a `!study
# figure_style.<key>` reads) and "variable_labels" (its code list
# `variable`, which derive:'s `label:` reads).  Its old forms stop
# (.study_yml_form_check()).
.tr_study <- function(study, who) {
  if (is.null(study)) return(study)
  if (is.list(study)) {
    .study_yml_form_check(study, attr(study, "study_dir"))
    # (a list with its folder and no figure style or labels given: the folder's)
    sd <- attr(study, "study_dir")
    if (!is.null(sd)) {
      for (k in c("figure_style", "variable_labels", "codelists")) if (is.null(attr(study, k))) {
        attr(study, k) <- .tr_study_defaults(sd)[[k]]
      }
    }
    return(study)
  }
  if (!is.character(study) || length(study) != 1L) {
    stop(who, ": `study` is study.yml read as a list, the file or the study folder.", call. = FALSE)
  }
  is_dir <- dir.exists(study)
  f <- if (is_dir) .study_path("study", study) else study
  sd <- normalizePath(if (is_dir) study else dirname(study), winslash = "/", mustWork = FALSE)
  if (!file.exists(f)) stop(who, ": no file ", f, call. = FALSE)
  out <- .series_read_yaml(f) %||% list()
  .study_yml_form_check(out, sd, f)
  d <- .tr_study_defaults(sd)
  structure(out, study_dir = sd, figure_style = d$figure_style, variable_labels = d$variable_labels,
            codelists = d$codelists)
}

# A study folder's figure style standard (its spec/defaults.yml
# `figure_style:`) and variable labels (its code list `variable`: its own,
# else its series copies'); NULL where it has none
.tr_study_defaults <- function(dir) {
  # (kept while the study's spec files are as they were, tflspec#1392:
  # each report's fold read them again)
  stamp <- .spec_files_stamp(dir, outputs = FALSE)
  if (is.null(stamp)) return(.tr_study_defaults_now(dir))
  .keep_pure("tr_study_defaults", list(dir, stamp, .kept_state()), function() .tr_study_defaults_now(dir))
}
.tr_study_defaults_now <- function(dir) {
  spec <- .spec_dir(dir)
  f <- file.path(spec, "defaults.yml")
  d <- if (file.exists(f)) .series_read_yaml(f)
  # (all the study's lists: the groups of a comparison are read from the by variable's;
  # only the variable labels' when they do not read)
  own <- tryCatch(suppressWarnings(.study_codelists_read(d$codelists)),
                  error = function(e) .study_codelists_read(d$codelists[names(d$codelists) %in% "variable"]))
  # (two series' lists that differ: said when the study is read)
  cl <- suppressWarnings(.study_codelists_with_series(own, spec))
  list(figure_style = d$figure_style, variable_labels = cl[["variable"]], codelists = cl)
}

# A study spec's study.yml as .tr_study() gives it: with its folder, so
# that its series are read from its copies, its figure style and its
# variables' labels
.tr_study_of <- function(study) {
  structure(study$study %||% list(), study_dir = study$dir, figure_style = study$figure_style,
            variable_labels = study$codelists[["variable"]], codelists = study$codelists)
}

# A report (a tfl_output) on a series template folded by .tr_resolve(), its
# study a study spec: the report fold's (.report_fold_series_tpl()), the
# sheets' (.to_spec_series_tpl()), the page's (.page_layers_of()) and the column
# header's (.ch_resolved()).  In its own series' scope (.with_series_fns()), whoever
# asks: one report has one fold.  Kept
# across calls (tflspec#1392: the cold path folded each report two or three
# times, in as many calls) by what the fold reads -- the report, the
# study, the package's options, the series functions in scope -- and the
# stamp of the files of the study's spec folder but its reports'
# (.spec_files_stamp(): its copies of the series, its defaults and code
# lists): a file written again is read again.  A fold reads no report's
# file: its own report is in the key, and none reads another's.  Hashing
# every report's file was most of a kept fold's time (tflplanner#1203).  A study with no spec folder
# of its own, or one not read from a folder: folded each time.
.tr_resolve_of <- function(output, study) {
  st <- .tr_study_of(study)
  .with_series_fns(output, study_dir = .series_study_dir(study), expr = {
    fold <- function() .tr_resolve(.output_to_list(output), study = st)
    stamp <- .spec_files_stamp(study$dir, outputs = FALSE)
    fns <- .ctx("series_fns")
    if (is.null(stamp)) fold() else
      .keep_pure("tr_resolve", list(output, st, .kept_state(), if (!is.null(fns)) rlang::hash(fns), stamp), fold)
  })
}

# The files of a study's spec folder, each by its path, size and
# modification time (`outputs = FALSE`: its reports' folder left out); NULL
# when the study has no spec folder of its own (a flat study: its folder
# holds its data and output too).  Once a call (R/call_once.R).
.spec_files_stamp <- function(dir, outputs = TRUE) {
  if (!is.character(dir) || length(dir) != 1L || is.na(dir)) return(NULL)
  spec <- file.path(dir, tfl_study_layout()[["spec"]])
  if (!dir.exists(spec)) return(NULL)
  .once("spec_files_stamp", list(spec, outputs, .call_once_options()), function() {
    top <- list.files(spec, all.files = TRUE, no.. = TRUE)
    if (!outputs) top <- setdiff(top, .study_file("outputs"))
    top <- file.path(spec, top)
    sub <- dir.exists(top)
    f <- c(top[!sub], list.files(top[sub], recursive = TRUE, full.names = TRUE, all.files = TRUE))
    .files_stamp(f)
  })
}

# Files by their path, size and a hash of their bytes (a file gone: NA).
# The bytes, not the modification time: a file written again within the
# same second at the same size (a test, a fast save) must not look unchanged.
.files_stamp <- function(f) {
  if (!length(f)) return(character())
  paste(f, file.size(f), unname(tools::md5sum(f)), sep = ":")
}

# The series of a template file `tf`: the study's copy of series.yml (next
# to the copied template) when `study_dir` is given, else the source's.
.tr_series <- function(template, tf, study_dir, who) {
  s <- sub("/.*$", "", template)
  path <- dirname(dirname(tf))
  if (is.null(study_dir)) {
    # (the series.yml beside the template's own series folder: of two source
    # roots holding the series, the one the template was found in)
    if (!file.exists(.series_spec_file(path))) {
      stop(who, ": series ", s, " has no series.yml beside ", template, " (", .series_spec_file(path),
           ").", call. = FALSE)
    }
    return(.series_read_at(path, s, "tfl_series_read()"))
  }
  if (!file.exists(.series_spec_file(path))) {
    stop(who, ": series ", s, " is not copied into the study (no ", .series_spec_file(path),
         "): ", .study_copy_hint(study_dir, template), ".", call. = FALSE)
  }
  .series_read_at(path, s, who)
}

# where a param's default came from (the first value under its path)
.tr_origin <- function(origins, prefix) {
  hit <- origins[names(origins) == prefix | startsWith(names(origins), paste0(prefix, "."))]
  if (length(hit)) hit[[1L]] else "template"
}

# The value of an argument whose declared type is `logical` or a number
# alone (SR1364, SR1365): yes / no / on / off (YAML 1.1 words the reader
# keeps as text, #865) read as TRUE / FALSE, so every consumer -- the ARD
# side, `when:`, `if:` -- sees a real TRUE / FALSE; any other value stops,
# naming the argument.  `{name}` spots, R code (`!r`) and none are left as
# they are; an argument that also takes a word or an expression (a type
# with a `|`) keeps taking it: only `logical`, `number` and `integer` are
# checked here.
.tr_typed_value <- function(val, type, p, from, template, who) {
  if (is.null(val) || is.na(type) || inherits(val, c("tfl_r", "tfl_unset"))) return(val)
  if (!type %in% c("logical", "number", "integer")) return(val)
  if (length(val) != 1L || is.list(val)) return(val)  # (.tr_one_value() says it)
  spot <- is.character(val) && grepl("{", val, fixed = TRUE)
  if (spot || is.na(val)) return(val)
  shown <- encodeString(as.character(val), quote = "\"")
  if (identical(type, "logical")) {
    if (is.logical(val)) return(val)
    w <- if (is.character(val)) tolower(trimws(val)) else ""
    if (w %in% c("yes", "on", "true")) return(TRUE)
    if (w %in% c("no", "off", "false")) return(FALSE)
    stop(who, ": ", template, "'s ", p, " is yes or no (true or false); ", from, " gives ", shown,
         ". Write `", p, ": yes` or `", p, ": no`.", call. = FALSE)
  }
  if (is.numeric(val)) return(val)
  if (is.character(val) && !is.na(suppressWarnings(as.numeric(val)))) return(val)
  stop(who, ": ", template, "'s ", p, " is a number; ", from, " gives ", shown,
       ". Write a number, `", p, ": 5`.", call. = FALSE)
}

# An argument of a one-value type (string, number, logical, column, level,
# enum[...]) is one value, and an enum's one of its values: by the declared
# type, before the template's derive: and steps use it (a list there would
# stop later in a call's argument, or an enum's other value leave its
# steps out without a word).  Rules between arguments are not here.
.tr_one_value <- function(val, type, values, p, origin, template, who) {
  if (is.null(val) || is.na(type)) return(invisible())
  one <- type %in% c("string", "number", "logical", "column", "level") ||
    startsWith(type, "enum[")
  if (!one) return(invisible())
  if (any(startsWith(.type_members(type), "map<column,enum["))) {
    return(.tr_word_or_map(val, type, p, origin, template, who))
  }
  from <- if (identical(origin, "report")) "the report" else origin
  if (length(val) != 1L || (is.list(val) && !inherits(val, "tfl_r"))) {
    stop(who, ": ", template, "'s ", p, " is one value (", type, "); ", from, " gives ",
         length(val), ".", call. = FALSE)
  }
  if (length(values) && !inherits(val, "tfl_r") && !as.character(val) %in% values) {
    stop(who, ": ", template, "'s ", p, " is one of ", paste(values, collapse = ", "),
         "; ", from, " gives ", encodeString(as.character(val), quote = "\""), ".",
         call. = FALSE)
  }
  invisible()
}

# An argument of the type `enum[...]|map<column,enum[...]>` (t_hierarchy's
# sort_by): one word for every variable, or a word by variable.  A list
# without names stops, showing the two forms.
.tr_word_or_map <- function(val, type, p, origin, template, who) {
  if (inherits(val, c("tfl_r", "tfl_unset"))) return(invisible())
  from <- if (identical(origin, "report")) "the report" else origin
  words <- .arg_enum_values(type)
  if (is.null(names(val)) && (length(val) != 1L || is.list(val))) {
    stop(who, ": ", template, "'s ", p, " is one word for every variable (`", p, ": ", words[1L],
         "`), or a word by variable (`", p, ": {<variable>: ", if ("levels" %in% words) "levels" else words[length(words)], "}`); ", from,
         " gives a list of ", length(val), ".", call. = FALSE)
  }
  for (i in seq_along(val)) {
    v <- val[[i]]
    if (is.null(v) || inherits(v, "tfl_r")) next
    v <- as.character(unlist(v))
    if (length(v) != 1L || !v %in% words) {
      stop(who, ": ", template, "'s ", p, if (!is.null(names(val))) paste0(" (", names(val)[i], ")"),
           " is one of ", paste(words, collapse = ", "), "; ", from, " gives ",
           paste(encodeString(v, quote = "\""), collapse = ", "), ".", call. = FALSE)
    }
  }
  invisible()
}

# The names of such a map are the values of the argument its definition's
# `choices: from_args(<argument>)` names, once every argument is known
.tr_word_map_names <- function(defs, env, template, who) {
  for (i in which(grepl("|map<column,enum[", defs$type, fixed = TRUE))) {
    val <- env[[defs$name[i]]]
    from <- regmatches(defs$choices[[i]], regexec("^from_args[(]([A-Za-z0-9._]+)[)]$", defs$choices[[i]]))
    arg <- unlist(lapply(from, `[`, 2L))
    if (is.null(names(val)) || length(arg) != 1L || is.na(arg)) next
    has <- as.character(unlist(env[[arg]]))
    bad <- setdiff(names(val), has)
    if (length(bad)) {
      stop(who, ": ", template, "'s ", defs$name[i], " names ", paste(bad, collapse = ", "),
           ", not a variable of ", arg, " (", paste(has, collapse = ", "), ").", call. = FALSE)
    }
  }
  invisible()
}

# A number argument's value inside the range of its definition (min: and
# max:, both inside; 1-8-18): the error names the template, the argument and
# the range.  Not judged: no value, R code, a value that is not one number
# (the type's check says that).
.tr_range_value <- function(val, min, max, p, origin, template, who) {
  if (is.null(val) || length(min) != 1L || length(max) != 1L || (is.na(min) && is.na(max))) {
    return(invisible())
  }
  if (inherits(val, c("tfl_r", "tfl_unset")) || length(val) != 1L || is.list(val)) return(invisible())
  num <- suppressWarnings(as.numeric(val))
  if (is.na(num)) return(invisible())
  if ((!is.na(min) && num < min) || (!is.na(max) && num > max)) {
    from <- if (identical(origin, "report")) "the report" else origin
    stop(who, ": ", template, "'s ", p, " is a number ", .arg_range_text(min, max), "; ", from,
         " gives ", format(num), ".", call. = FALSE)
  }
  invisible()
}

# A row of a rows argument in a message: its id, else its position
.tr_row_name <- function(r, j) {
  id <- as.character(unlist(r[["id"]] %||% r[["analysis_id"]]))[1L]
  paste("row", if (is.na(id) || !nzchar(id)) j else id)
}

# A rows argument whose column picks a data row (`choices: objects(data)`,
# t_event's events: data): each row's value is one of the report's data rows,
# the template's or its own.  (A row the report renamed is said elsewhere.)
.tr_rows_data <- function(env, params, rows, renamed, template, who) {
  if (!is.list(rows) || !is.null(names(rows))) return(invisible())
  one <- function(v) if (is.factor(v)) as.character(v)[1L] else if (length(v) == 1L && !is.object(v) && !is.list(v) && !is.na(v)) trimws(as.character(v)) else ""
  ids <- vapply(rows, function(r) one(r[["id"]]), "")
  for (p in names(params)) {
    cols <- if (is.list(params[[p]])) params[[p]][["columns"]]
    if (!is.list(cols)) next
    pick <- names(cols)[vapply(cols, function(cd) is.list(cd) && identical(cd[["choices"]], "objects(data)"), NA)]
    val <- if (length(pick)) env[[p]]
    if (is.data.frame(val)) val <- lapply(seq_len(nrow(val)), function(i) as.list(val[i, , drop = FALSE]))
    if (!is.list(val) || !is.null(names(val))) next
    for (j in seq_along(val)) for (k in pick) {
      v <- if (is.list(val[[j]])) one(val[[j]][[k]]) else ""
      if (nzchar(v) && !v %in% c(ids, renamed)) {
        stop(who, ": ", template, "'s ", p, " (", .tr_row_name(val[[j]], j), "): ", k, " is one of the report's data rows (",
             paste(ids, collapse = ", "), "); the report gives ", encodeString(v, quote = "\""), ".", call. = FALSE)
      }
    }
  }
  invisible()
}

# A rows argument whose columns declare enum[...]: each row's value in such
# a column is one of the values, checked here as an argument's is
# (.tr_one_value()), for every template.  The error names the template, the
# argument, the row (its id, or its position) and the values.  An empty cell
# (the column's own default), a `{name}` spot and R code are not checked.
.tr_rows_enum <- function(val, columns, p, origin, template, who, an_ids = character()) {
  # (a data.frame is its rows, as pairs: reads it)
  if (is.data.frame(val)) {
    val <- lapply(seq_len(nrow(val)), function(i) as.list(val[i, , drop = FALSE]))
  }
  if (is.null(val) || !is.list(val) || is.object(val) || !is.list(columns)) return(invisible())
  enums <- list()
  for (k in names(columns)) {
    ty <- if (is.list(columns[[k]])) columns[[k]][["type"]] else NULL
    if (is.character(ty) && length(ty) == 1L && startsWith(ty, "enum[")) {
      enums[[k]] <- .arg_enum_values(ty)
    }
  }
  # a column with `item_id: true` is the id of an analysis item the row
  # makes: it is given (not blank) and is not one of the template's own
  # analysis ids (a clash of two items)
  idc <- names(columns)[vapply(columns, function(cd) is.list(cd) && isTRUE(cd[["item_id"]]), NA)]
  if (!length(enums) && !length(idc)) return(invisible())
  # (a factor column is its labels)
  if (is.list(val) && is.null(names(val))) {
    val <- lapply(val, function(r) {
      if (is.list(r) && !is.object(r)) r[] <- lapply(r, function(x) if (is.factor(x)) as.character(x) else x)
      r
    })
  }
  rows <- if (is.null(names(val))) val else list(val)
  seen <- character()
  from <- if (identical(origin, "report")) "the report" else origin
  an_ids <- an_ids[!is.na(an_ids)]
  for (j in seq_along(rows)) {
    r <- rows[[j]]
    if (!is.list(r) || is.object(r)) next
    for (k in idc) {
      v <- r[[k]]
      v <- if (is.null(v) || is.object(v) || is.list(v) || length(v) != 1L || is.na(v)) "" else as.character(v)
      if (!nzchar(trimws(v))) {
        stop(who, ": ", template, "'s ", p, " (row ", j, "): ", k, " is needed, the row's id.",
             call. = FALSE)
      }
      if (v %in% an_ids) {
        stop(who, ": ", template, "'s ", p, " (row ", j, "): ", k, " ", encodeString(v, quote = "\""),
             " is an analysis id of the template (", paste(an_ids, collapse = ", "),
             "); give the row another id.", call. = FALSE)
      }
      if (v %in% seen) {
        stop(who, ": ", template, "'s ", p, " (row ", j, "): ", k, " ", encodeString(v, quote = "\""),
             " is in two rows; give each row an id of its own.", call. = FALSE)
      }
      seen <- c(seen, v)
    }
    for (k in names(enums)) {
      v <- r[[k]]
      if (is.null(v) || is.object(v) || is.list(v) || length(v) != 1L || is.na(v)) next
      v <- as.character(v)
      if (!nzchar(v) || grepl("{", v, fixed = TRUE) || v %in% enums[[k]]) next
      stop(who, ": ", template, "'s ", p, " (", .tr_row_name(r, j), "): ", k, " is one of ",
           paste(enums[[k]], collapse = ", "), "; ", from, " gives ",
           encodeString(v, quote = "\""), ".", call. = FALSE)
    }
  }
  invisible()
}

# An argument of a list type (list<...>, alone or beside other members) the
# report gives: an empty field is "not given" (the argument left out, the
# template's default) and "(none)" is !unset, so a given list is never empty,
# has no "" or NA entry, and is not a map where only sequences are declared
# (a map of "" is what a field read as "name | text" rows gives).  A value
# from the template, the series or the study is not checked here; R code
# (!r) and other tagged values are not either.
.tr_list_value <- function(val, type, p, origin, template, who) {
  if (is.null(val) || is.na(type) || !identical(origin, "report") || is.object(val)) {
    return(invisible())
  }
  m <- .type_members(type)
  if (!any(startsWith(m, "list<"))) return(invisible())
  seq_only <- !any(grepl("^(map|vec|rows|call|step)<", m))
  blank <- function(e) {
    is.null(e) || (is.atomic(e) && !is.object(e) &&
                     (!length(e) || (length(e) == 1L && (is.na(e) || identical(as.character(e), "")))))
  }
  entries <- if (is.list(val)) val else as.list(val)
  why <- if (!length(val)) {
    "an empty list"
  } else if (seq_only && any(nzchar(names(val) %||% ""))) {
    "a map (name: value)"
  } else if (any(vapply(entries, function(e) is.atomic(e) && length(e) == 1L && !is.object(e) &&
                          is.na(e), NA))) {
    "an NA entry"
  } else if (any(vapply(entries, blank, NA))) {
    "an empty entry (\"\")"
  }
  if (is.null(why)) return(invisible())
  stop(who, ": ", template, "'s ", p, " is a list (", type, "); the report gives ", why,
       ". Leave ", p, " out for the template's default, or write !unset for none.",
       call. = FALSE)
}

# The type of a header's cells (col_header): the tables sheet's col_header
# columns, plan_col_header(header = ).  A type is one of them by its start (a
# row of line, cols, span and text, then the keys the template adds: align,
# bold ...), not by its whole text, which changes with the keys; the keys a
# cell may have are those the type names (.tr_header_cells_keys()).
.tr_header_cells_start <- "rows<line, cols, span, text"
.tr_is_header_cells <- function(type) !is.na(type) & startsWith(as.character(type), .tr_header_cells_start)
.tr_header_cells_keys <- function(type) trimws(strsplit(sub("^rows<(.*)>$", "\\1", type), ",", fixed = TRUE)[[1L]])

# A header's cells the report gives: each a map of line, cols, span and
# text, with a line and cols.  The old row form of t_summary's
# col_header ({row_label: , .values: }, plan_col_header(lines = )) stops,
# saying how a cell is written (canon 11-28: no alias for the old shape)
.tr_header_cells <- function(env, defs, given, template, who) {
  for (p in defs$name[.tr_is_header_cells(defs$type) & defs$name %in% names(given)]) {
    ok <- .tr_header_cells_keys(defs$type[match(p, defs$name)])
    v <- env[[p]]
    if (is.null(v) || is.object(v)) next
    rows <- if (is.list(v) && is.null(names(v))) v else list(v)
    keys <- unique(unlist(lapply(rows, function(r) if (is.list(r)) names(r) else NA_character_)))
    bad <- setdiff(keys, ok)
    miss <- !all(vapply(rows, function(r) is.list(r) && all(c("line", "cols") %in% names(r)), NA))
    if (!length(bad) && !miss) next
    stop(who, ": ", template, "'s ", p, " is the header's cells, one row a cell (",
         paste(ok, collapse = ", "), "; a line and cols in each), as the tables sheet's col_header",
         if (length(bad)) paste0("; not a cell's key: ", paste(bad[!is.na(bad)], collapse = ", ")),
         if (any(c("row_label", ".values") %in% bad))
           paste0(". The old row form ({row_label: , .values: }) is gone: write each cell as a row,",
                  " {line: \"1\", cols: row_label, text: \"\"} and",
                  " {line: \"1\", cols: .values, text: \"{col}\"}"),
         ".", call. = FALSE)
  }
  invisible()
}

# A map as read (a named list, not a tagged value); an empty list is one too
.tr_is_map <- function(x) {
  is.list(x) && !is.object(x) && (!length(x) || .series_is_map(x))
}

# Whether a report's map for an argument is laid over its default (SR0086:
# only the names the report writes): a map argument with a default of the
# series, the study or the template's own map; not an ordered one (`cells`,
# the rows of a statistics block), which a report that writes some means as
# those alone.  `defs` is the template's argument definitions, `i` the row.
.tr_map_over_default <- function(defs, i) {
  kind <- defs$default_kind[[i]]
  startsWith(defs$type[[i]], "map<") && !is.na(kind) &&
    (kind %in% c("series", "study") || (identical(kind, "value") && !isTRUE(defs$ordered[[i]])))
}

# `over` put over `base` name by name (canon e023312): a name `over` writes
# replaces the base's, a map value merges into the base's map of that name,
# and `!unset` removes the name; the base's other names stay.  Nothing left
# is NULL (as `!unset` for the whole argument); a map inside left empty
# drops its name.
.tr_merge_map <- function(base, over) {
  out <- if (.tr_is_map(base)) base else list()
  attributes(out) <- if (length(out)) list(names = names(out))
  for (k in names(over)) {
    v <- over[[k]]
    if (inherits(v, "tfl_unset")) {
      out[[k]] <- NULL
    } else if (.tr_is_map(v)) {
      out[[k]] <- .tr_merge_map(out[[k]], v)
    } else {
      out[k] <- list(v)
    }
  }
  if (length(out)) out
}

# The report's analysis set and the template's set parameter (A2, A2-T,
# canon 11-15: the set lives on the report's data; the template's set
# parameter `sp` -- the one that fills its subjects row, or its data map's
# `population: "{...}"`, found from the template, not by a name; NA none --
# is that value, its default the template's).  One rule for every template:
# - the set the report says beside its arguments (.tpl_set_beside(): its
#   data map's `population`, `data: {population: SAF}`, else `common:
#   population` until `common` goes) is the parameter's value when the
#   report does not give it; given both, they are one value, or it stops
#   (.tpl_set_fill(): the set is written twice);
# - a template with no set parameter takes no set on the data map (it
#   stops: no claim the program does not keep; `common:` is left as it was);
# - the data map says the set only: it is no data rows (those are a list,
#   merged by id), and another key stops, naming it.
# list(data = the report's data rows, given = its arguments)
.tr_report_set <- function(report, given, sp, template, who) {
  d <- report[["data"]]
  map <- is.list(d) && length(d) && !is.null(names(d))
  if (map) {
    other <- setdiff(names(d), "population")
    if (length(other)) {
      stop(who, ": ", template, ": the report's data is a map (", paste(other, collapse = ", "),
           "); a template report's data map says its analysis set only (data: {population: SAF}), ",
           "its own data are rows by id (data: [{id: ..., ...}]).", call. = FALSE)
    }
  }
  set <- .tpl_set_beside(report)
  rows <- if (!map) d
  if (is.na(set)) return(list(data = rows, given = given))
  if (is.na(sp)) {
    if (map) {
      stop(who, ": ", template, " takes no analysis set (it fills none from an argument); ",
           "the report's data says ", set, ".", call. = FALSE)
    }
    return(list(data = rows, given = given))
  }
  # (the parameter given `!unset`, no set, beside a set: two sets too)
  if (inherits(given[[sp]], "tfl_unset")) {
    stop(who, ": ", template, ": ", .set_twice_text(
      sprintf("the template argument `%s` (none)", sp), sprintf("the report's data (%s)", set)),
      ", on the report's data.", call. = FALSE)
  }
  list(data = rows, given = .tpl_set_fill(given, sp, report, who))
}

# The parameter a template's data map fills its set from (a figure's
# `data: {population: "{population}"}`; `names_ok` its parameters): NA none
.tr_map_set_param <- function(tpl, names_ok) {
  d <- tpl[["data"]]
  p <- if (is.list(d) && !is.null(names(d))) d[["population"]]
  if (!is.character(p) || length(p) != 1L || !grepl("^[{][A-Za-z_][A-Za-z0-9_]*[}]$", p)) {
    return(NA_character_)
  }
  p <- substr(p, 2L, nchar(p) - 1L)
  if (p %in% names_ok) p else NA_character_
}

# A series figure template's content function (its content card's, a name
# of .fig_content_table()): its `check` on the arguments it takes, the
# template's name in the message
.tr_fig_check <- function(fig, env, template, who) {
  if (!is.character(fig) || length(fig) != 1L) return(invisible())
  e <- .fig_content_table()[[fig]]
  if (is.null(e) || !is.function(e$check)) return(invisible())
  m <- e$check(env[intersect(e$params, names(env))])
  if (!is.null(m)) stop(who, ": ", template, "'s ", m, call. = FALSE)
  invisible()
}

# The value a report's template: writes for the argument `p`, as written
# (its tags not resolved): flat, or under args / data / analysis / content /
# page as .tr_given() reads them; NULL when it does not write it
.tr_raw_given <- function(t, p) {
  if (!is.list(t)) return(NULL)
  if (p %in% names(t)) return(t[[p]])
  for (k in c("args", "data", "analysis", "content", "page")) {
    v <- t[[k]]
    if (is.list(v) && !is.null(names(v)) && p %in% names(v)) return(v[[p]])
  }
  NULL
}

# A report's none for an optional argument whose `unset: stop` (canon 1.20)
# says the template needs a value; `raw` is what the report wrote.  Its
# `!unset`, or a `!study K` that finds no value in the study and has no
# fallback (the report wrote no `!unset`): each says what it was.
.tr_unset_stop <- function(p, raw, def, template, who) {
  has_def <- !is.null(def) && !inherits(def, "tfl_unset")
  if (inherits(raw, "tfl_study_ref")) {
    k <- raw$key
    fb <- if ("fallback" %in% names(raw)) " and its fallback is none" else " and gives no fallback"
    stop(who, ": ", template, "'s ", p, " needs a value (unset: stop); the report's !study ", k,
         " finds none in the study (missing, ~ or !unset there)", fb, ". ",
         "Give the study a value at ", k, ", a fallback (!study {key: ", k, ", fallback: ...})",
         if (has_def) paste0(", or leave ", p, " out for the template's default"), ".",
         call. = FALSE)
  }
  stop(who, ": ", template, "'s ", p, " cannot be none (!unset): the template needs a value ",
       "(unset: stop). ",
       if (has_def) paste0("Leave ", p, " out for the template's default, or give a value.") else "Give a value.",
       call. = FALSE)
}

# The arguments a template renamed: the old name by the new one (an old form: the
# report that writes it stops and is told the new name).  `stats` of t_response and
# t_survival is `rows` (the blocks of rows); another template's `stats` is not this
# one's, so it counts only where the template has the new name
.tpl_renamed_args <- c(stats = "rows")

# An argument a kind of template no longer has, with what to do about it
# (SR1551): by the argument's name, then by the kind of the template.  A
# listing prints the data's values, so it has no statistics to format.
.tpl_removed_args <- list(
  formats = c(listing = "a listing prints no statistics, so it has no formats: remove `formats`")
)

# The report's arguments: `template:` without `name`, its step sections
# (data, analysis, content, page) and a flat `args:` read as one map
# (.tpl_args_placed(), the one rule of where an argument sits)
.tr_given <- function(t, names_ok, template, who, kind = NA_character_) {
  out <- .tpl_args_placed(t, own = names_ok, name = template)$args
  bad <- setdiff(names(out), names_ok)
  .tpl_compare_names_stop(out, bad, names_ok, template, who)
  gone <- bad[bad %in% names(.tpl_removed_args) & !is.na(kind) &
                vapply(bad, function(b) kind %in% names(.tpl_removed_args[[b]]), NA)]
  if (length(gone)) {
    stop(who, ": ", template, "'s argument `", gone[1L], "` is no longer read: ",
         .tpl_removed_args[[gone[1L]]][[kind]], ".", call. = FALSE)
  }
  if (length(bad)) {
    near <- vapply(bad, function(b) .near_name(b, names_ok), "")
    say <- ifelse(is.na(near), "", sprintf(" (did you mean `%s`?)", near))
    # (an argument that was renamed: the old name is an old form, and the stop names the new one)
    was <- .tpl_renamed_args[bad]
    was <- !is.na(was) & unname(.tpl_renamed_args[bad]) %in% names_ok
    if (any(was)) {
      b <- bad[was][1L]
      stop(who, ": ", template, "'s argument `", b, "` is no longer read: write `", .tpl_renamed_args[[b]], "` (the same list).",
           call. = FALSE)
    }
    stop(who, ": ", template, " has no argument ", paste0(bad, say, collapse = ", "),
         "; its arguments: ", paste(names_ok, collapse = ", "), ".", call. = FALSE)
  }
  # (an argument written `~`, YAML null, is not given: the template's default,
  # as when it is left out.  None -- not passed -- is `!unset`; NULL itself
  # is `!r NULL`.  Canon 2026-11-24, the 318 distinction kept)
  out[!vapply(out, is.null, NA)]
}

# One analysis item as its analyses (canon fc7bd00).  `analyses: {per, ids}`:
#   per: variable   an analysis a variable, its id ids[var] else the variable
#   per: level      one row, analysis_per "level" (the generator's ids a level)
#   per: [cols]     one row, analysis_per the columns |-joined (an id a value);
#                   ids after them as ids:VALUE=ID,...
#   no per          one analysis, the item's id
# labels ({variable: heading}) and value_labels ({variable: {code: text}}) as
# one map for plan_labels(): a variable in both keeps its heading -- under
# `variable` for a table whose rows are `variable` (`keys`, the table's cols
# and rows: .plan_labels_args()), else (and for a key column) written under
# its own name in front of its values (the heading a value_labels entry
# gives itself under that name wins)
.tr_merge_labels <- function(labels, value_labels, template, keys = character()) {
  if (is.null(value_labels)) return(labels)
  out <- .plan_labels_args(labels, keys)
  for (v in names(value_labels)) {
    vl <- value_labels[[v]]
    if (is.null(vl) || inherits(vl, "tfl_unset")) next
    if (inherits(vl, "tfl_r")) {
      # R (a study list, c(F = "Female")): the heading goes in front of it in R
      if (inherits(try(str2lang(as.character(unclass(vl))), silent = TRUE), "try-error")) {
        stop("template ", template, ": value_labels: ", v, " is neither a map ({code: text}) nor R: ",
             as.character(unclass(vl)), call. = FALSE)
      }
      head <- out[[v]]
      out[[v]] <- if (is.null(head)) vl else .tr_label_pair(v, head, vl)
      next
    }
    if (!is.list(vl) || is.null(names(vl)) || !all(nzchar(names(vl)))) {
      # (neither a map, a reference to a code list nor R: the value is shown, a
      # plain text too, SR1386)
      shown <- if (is.character(vl)) paste(vl, collapse = ", ") else paste(deparse(vl), collapse = " ")
      stop("template ", template, ": value_labels: ", v, " is neither a map ({code: text}) nor R: ",
           shown, call. = FALSE)
    }
    head <- out[[v]]
    if (is.character(head) && length(head) == 1L && !v %in% names(vl)) {
      vl <- c(stats::setNames(list(head), v), vl)
    }
    out[[v]] <- vl
  }
  if (length(out)) out else NULL
}

# A template's labels map ({name: text or value labels}) as plan_labels()'
# arguments: the one rule every template takes (tfl_template_resolve(), the
# registry's demog), so a report's program says the same call whichever way
# it is made (tflspec#856) -- the call the sheets write too (spec_code.R:
# the variables' headings under `variable`).  For a table whose rows are
# `variable` (`keys`: its cols and rows), every variable's heading goes
# under `variable`, first, after any `variable` entry the map has: one text
# named by a variable, and a value-labels map's entry under its own
# variable's name (`SEX: {SEX: Sex, F: Female}`).  rtfreporter reads the
# headings from that one entry once it is there, so none may stay outside
# it.  A key column's heading and the value labels (a named text, a list of
# them, a reference to a study list) stay under their own name, in order;
# a table without `variable` keeps the map as it is.
.plan_labels_args <- function(labels, keys = character()) {
  if (!length(labels)) return(list())
  labels <- as.list(labels)
  if (!"variable" %in% keys) return(labels)
  nm <- names(labels) %||% rep("", length(labels))
  plain <- function(x) !inherits(x, c("tfl_r", "tfl_unset", "tfl_call"))
  # (a `variable` entry in R cannot take more names: the map as it is)
  if (!plain(labels[["variable"]])) return(labels)
  var <- if (!is.null(labels[["variable"]])) as.list(labels[["variable"]]) else list()
  rest <- list()
  for (i in seq_along(labels)) {
    v <- nm[i]
    x <- labels[[i]]
    if (identical(v, "variable")) next
    if (!nzchar(v) || v %in% keys || !plain(x)) {
      rest <- c(rest, stats::setNames(list(x), v))
      next
    }
    if (is.character(x) && length(x) == 1L && !is.na(x) && is.null(names(x))) {
      var[[v]] <- x
      next
    }
    # (a value-labels map with the variable's own heading in it)
    xn <- names(x)
    if (!is.null(xn) && v %in% xn && (is.character(x) || is.list(x))) {
      h <- x[[match(v, xn)]]
      if (is.character(h) && length(h) == 1L && !is.na(h)) {
        var[[v]] <- h
        x <- x[xn != v]
      }
    }
    if (length(x)) rest <- c(rest, stats::setNames(list(x), v))
  }
  if (!length(var)) return(rest)
  c(list(variable = var), rest)
}

# A card's function name: its one key besides the reserved ones (`id`,
# `when`, .card_reserved); "" for anything else
.tr_card_fn <- function(it) {
  if (!is.list(it) || is.null(names(it))) return("")
  fn <- setdiff(names(it), .card_reserved)
  if (length(fn) == 1L) fn else ""
}

# The table's keys (its table_plan item's cols and rows) in a template's
# content as its file writes it (`- table_plan: {cols, rows}`)
.tr_plan_keys <- function(content) {
  first <- .tr_card_fn
  tp <- match("table_plan", vapply(content, first, ""))
  if (is.na(tp) || !is.list(content[[tp]]$table_plan)) return(character())
  as.character(unlist(content[[tp]]$table_plan[c("cols", "rows")], use.names = FALSE))
}

# The template's plan_labels items in plan_labels()' arguments
# (.plan_labels_args()), with the table's keys
.tr_labels_args <- function(content) {
  keys <- .tr_plan_keys(content)
  if (!"variable" %in% keys) return(content)
  for (k in seq_along(content)) {
    it <- content[[k]]
    if (!identical(.tr_card_fn(it), "plan_labels")) next
    a <- it$plan_labels
    if (is.list(a) && !is.null(names(a))) it$plan_labels <- .plan_labels_args(a, keys)
    content[[k]] <- it
  }
  content
}

.tr_item <- function(it, env, template) {
  shadow <- as.character(unlist(it$params))
  # (a param is the row's function's argument, written bare inside
  # dplyr::filter() and dplyr::mutate(): a name the ARD has itself -- a
  # cards column, analysis_id, output_id, population_id -- would read the
  # column instead, so it stops; so do data and ard, the function's own
  # names for its rows and its result)
  own <- shadow[.ard_own_name(shadow) | shadow %in% c("data", "ard")]
  if (length(own)) {
    stop("template ", template, ": item ", it$id %||% "?", ": params: ",
         paste(own, collapse = ", "), " is a name the ARD uses itself (",
         "a cards column, analysis_id, output_id or population_id) or the ",
         "row function's own (data, ard); ",
         "give the param another name.", call. = FALSE)
  }
  cond <- it$conditions
  it$conditions <- NULL
  # (`analyses:` is the item's map of its analyses, {per, ids, id_prefix};
  # any other value -- a report SPEC row's ard_stack() calls, `!r`, `!unset`
  # -- is the row's own argument, filled as the others)
  an <- it$analyses
  per_map <- is.null(an) || is.list(an) && !is.object(an) &&
    (!length(an) || !is.null(names(an)) && all(names(an) %in% c("per", "ids", "id_prefix")))
  if (per_map) it$analyses <- NULL else an <- NULL
  an <- .tr_fill(an, env, shadow)
  f <- .tr_fill(it, env, shadow, in_rows = TRUE)
  # (the item's `where:` the template's and the report's both wrote: added
  # with "and", as for a data row, SR1379)
  if ("where" %in% names(f)) {
    f["where"] <- list(.where_join(f[["where"]], paste0("template ", template, ", item ", as.character(unlist(f[["id"]]) %||% "?")[1L], ", `where`")))
  }
  if ("where" %in% names(f) && is.null(f[["where"]])) f[["where"]] <- NULL
  if (!is.null(f$params)) f$params <- as.character(unlist(f$params))
  # (conditions filled to none, or `!unset`: the argument left out)
  cond <- if (!is.null(cond)) .tr_fill(cond, env)
  if (!is.null(cond) && !inherits(cond, "tfl_unset")) {
    f$conditions <- .tr_conditions(cond, shadow, f$id, template)
  }
  if (is.null(f$type)) f$type <- "ard"
  f <- .derive_map_in(f)
  per <- as.character(unlist(an$per))
  if (!length(per)) return(list(f))
  if (!identical(per, "variable")) {
    f$analysis_per <- paste(per, collapse = "|")
    # per: level with id_prefix: ids are <prefix>_ANY, <prefix>_L1, ...
    # (no prefix: ANY, L1, ...), each one replaced by its entry in `ids`;
    # written `level:<the ids, the any row's first>`
    if (identical(per, "level") && !is.null(an$id_prefix)) {
      pre <- as.character(unlist(an$id_prefix))
      pre <- if (length(pre) && nzchar(pre[1L])) paste0(pre[1L], "_") else ""
      d <- c("ANY", paste0("L", seq_along(f$variables)))
      ids <- an$ids
      new <- vapply(d, function(k)
        if (is.list(ids) && !is.null(ids[[k]])) as.character(ids[[k]]) else paste0(pre, k), "")
      f$analysis_per <- paste0("level:", paste(new, collapse = ","))
    } else if (!identical(per, "level") && is.list(an$ids) && length(an$ids)) {
      # per: [cols] with ids: the ids given for some values, after the
      # columns as `ids:VALUE=ID,...` (the rest take the values)
      ids <- vapply(an$ids, function(v) as.character(unlist(v))[1L], "")
      f$analysis_per <- paste(c(per, paste0("ids:", paste(names(ids), ids, sep = "=",
                                                         collapse = ","))), collapse = "|")
    }
    return(list(f))
  }
  .item_per_variable(f, an$ids)
}

# An item as an item a variable: each its variable's id in `ids`, else the
# variable's name (a template's `per: variable`, an analysis's analysis_ids)
.item_per_variable <- function(f, ids) {
  lapply(as.character(unlist(f$variables)), function(v) {
    g <- f
    g$id <- if (!is.null(ids[[v]])) as.character(ids[[v]]) else v
    g$variables <- v
    g
  })
}

# An item's conditions: rows as a data frame, its columns the item's params
# and, when a row gives one, analysis_id (canon b5db722: a row's own id; an
# empty cell or no column, the item's analyses: per rule) and data (the
# data row the row runs on instead of the item's, SR0944)
# (an !r cell as its text; a cell of several values a list column)
.tr_conditions <- function(rows, params, id, template) {
  rows <- Filter(Negate(is.null), rows)
  cols <- unique(unlist(lapply(rows, names)))
  own <- c("analysis_id", "data")
  bad <- setdiff(cols, c(params, own))
  if (length(bad)) {
    stop("template ", template, ": item ", id, ": conditions: ", paste(bad, collapse = ", "),
         " is not one of its params (", paste(params, collapse = ", "), ").", call. = FALSE)
  }
  out <- data.frame(row.names = seq_along(rows))
  for (p in c(params, intersect(own, cols))) {
    col <- lapply(rows, function(r) {
      v <- r[[p]]
      # (a condition written as a map of variable and value: its R, SR1531)
      if (p %in% .where_keys) v <- .where_arg_value(v, paste0("template ", template, ", item ", id, ", conditions, ", p))
      if (is.null(v)) NA_character_ else if (inherits(v, "tfl_r")) as.character(unclass(v)) else unlist(v)
    })
    if (all(lengths(col) == 1L)) out[[p]] <- unlist(col) else out[[p]] <- I(col)
  }
  out
}

# the names the template derives, while it is resolved: their values are made
# as they are meant to stand (.tr_derive_one()) and are put in as they are
.tr_state <- new.env()
.tr_state$derived <- character()

.tr_ref_re <- "\\{([A-Za-z_][A-Za-z0-9_.]*)\\}"

# a value as text, for a "{name}" inside text or R
.tr_as_text <- function(v) {
  if (is.null(v) || inherits(v, "tfl_unset")) return("NULL")
  if (inherits(v, "tfl_r")) return(as.character(unclass(v)))
  if (is.logical(v)) return(paste(ifelse(v, "TRUE", "FALSE"), collapse = ", "))
  if (is.list(v)) return(paste(vapply(v, .tr_as_text, ""), collapse = ", "))
  paste(as.character(v), collapse = ", ")
}

# Where each of the positions `at` of an R text lies: "code", "dq" (inside a
# "double-quoted" string) or "sq" (inside a 'single-quoted' one).  A comment, a
# `backtick name` and a raw string r"(...)" count as code: a value put there is
# not held by quotes.
.r_text_ctx <- function(s, at) {
  ch <- strsplit(s, "", fixed = TRUE)[[1L]]
  n <- length(ch)
  ctx <- rep("code", n)
  i <- 1L
  while (i <= n) {
    c1 <- ch[i]
    if (c1 == "#") {
      while (i <= n && ch[i] != "\n") i <- i + 1L
      next
    }
    if (c1 == "`") {
      i <- i + 1L
      while (i <= n && ch[i] != "`") i <- i + 1L
      i <- i + 1L
      next
    }
    if (c1 %in% c("\"", "'")) {
      raw <- i > 1L && ch[i - 1L] %in% c("r", "R") && (i == 2L || !grepl("[A-Za-z0-9._]", ch[i - 2L]))
      if (raw) {
        j <- i + 1L
        dash <- 0L
        while (j <= n && ch[j] == "-") { dash <- dash + 1L; j <- j + 1L }
        open <- if (j <= n) ch[j] else ""
        close <- c("(" = ")", "[" = "]", "{" = "}")[open]
        if (!is.na(close)) {
          end <- paste0(close, strrep("-", dash), c1)
          k <- j + 1L
          while (k <= n && paste(ch[k:min(n, k + nchar(end) - 1L)], collapse = "") != end) k <- k + 1L
          i <- k + nchar(end)
          next
        }
      }
      kind <- if (c1 == "\"") "dq" else "sq"
      j <- i + 1L
      while (j <= n && ch[j] != c1) {
        if (ch[j] == "\\") { ctx[j] <- kind; j <- j + 1L }
        if (j <= n) ctx[j] <- kind
        j <- j + 1L
      }
      i <- j + 1L
      next
    }
    i <- i + 1L
  }
  ctx[at]
}

# A value as the text of a string literal of the R text it is put into: the
# backslashes and the quote of the string written with a backslash, so that the
# program holds exactly the text, whatever it has in it.
.r_text_escape <- function(v, kind) {
  q <- if (identical(kind, "dq")) "\"" else "'"
  v <- gsub("\\", "\\\\", v, fixed = TRUE)
  gsub(q, paste0("\\", q), v, fixed = TRUE)
}

# the "{name}" spots of a text (not the shadowed ones, not unknown names)
.tr_text <- function(s, env, shadow = character(), r = FALSE) {
  # (a template's step that fills to nothing is left out: the report's step
  # `... |>` that the template's `{name}` follows ends where the report's does)
  tail_re <- paste0("\\s*\\|>[ \\t]*\n# step of [^\n]*\n[ \\t]*", .tr_ref_re, "\\s*$")
  if (grepl(tail_re, s, perl = TRUE)) {
    nm <- sub(paste0("(?s)^.*\n[ \\t]*", .tr_ref_re, "\\s*$"), "\\1", s, perl = TRUE)
    v <- env[[nm]]
    if (nm %in% names(env) && !nm %in% shadow &&
        (is.null(v) || inherits(v, "tfl_unset") || !nzchar(trimws(.tr_as_text(v))))) {
      s <- sub(tail_re, "", s, perl = TRUE)
    }
  }
  # (one pass from the left: "{{" and "}}" a brace each, "{name}" its
  # value -- so "{{col{index}}}" is "{col2}")
  m <- gregexpr(paste0("\\{\\{|\\}\\}|", .tr_ref_re), s, perl = TRUE)
  # (in an R text, a value that lands inside a string is that string's text)
  ctx <- if (r && m[[1L]][1L] > 0L) .r_text_ctx(s, as.integer(m[[1L]])) else character()
  k <- 0L
  regmatches(s, m) <- lapply(regmatches(s, m), function(hits) {
    vapply(hits, function(h) {
      k <<- k + 1L
      if (identical(h, "{{")) return("{")
      if (identical(h, "}}")) return("}")
      nm <- sub(paste0("^", .tr_ref_re, "$"), "\\1", h, perl = TRUE)
      if (!nm %in% names(env) || nm %in% shadow) return(h)
      v <- .tr_as_text(env[[nm]])
      if (length(ctx) && ctx[k] != "code" && !nm %in% .tr_state$derived) {
        # (a value written with a backslash before the quote, as the old fault made one
        # do by hand: printed as written now; the check says so, a note)
        if (grepl(if (ctx[k] == "dq") "\\\\\"" else "\\\\'", v)) {
          signalCondition(structure(class = c("tfl_hand_escape", "condition"), list(
            message = sprintf(paste0("the argument `%s` is `%s`: a backslash before a quote is printed as written ",
                                     "(the program holds the text as it is); the backslash is no longer needed"), nm,
                              .ai_one_line(v)), call = NULL, arg = nm)))
        }
        v <- .r_text_escape(v, ctx[k])
      }
      v
    }, "", USE.NAMES = FALSE)
  })
  s
}

# a whole "{name}" value: list(hit = TRUE, value = ...) or list(hit = FALSE)
.tr_whole <- function(s, env, shadow) {
  if (!grepl(paste0("^", .tr_ref_re, "$"), s, perl = TRUE)) return(list(hit = FALSE))
  nm <- sub(paste0("^", .tr_ref_re, "$"), "\\1", s, perl = TRUE)
  if (!nm %in% names(env) || nm %in% shadow) return(list(hit = FALSE))
  list(hit = TRUE, value = env[[nm]])
}

# The keys of a card, a data or an analysis row whose text is R
.tr_r_keys <- c("where", "args", "add", "code", "then", "post", "arrange", "expr")

# The keys of a data or analysis row whose text is R: each column of kind `r` in
# the table of the fields' kinds (.ard_field_kinds), not a list of names
.tr_row_r_keys <- function() {
  k <- .ard_field_kinds[c("analyses", "analysis_data")]
  unique(unlist(lapply(k, function(x) names(x)[x %in% "r"])))
}

# a value with its "{name}" spots filled in; `r`: the text is R (a `!r`, the value of an R key)
.tr_fill <- function(x, env, shadow = character(), r = FALSE, in_rows = FALSE) {
  if (is.null(x) || inherits(x, "tfl_unset")) return(x)
  if (inherits(x, "tfl_r")) {
    # (`!r "{x}"` with x nothing: nothing, as "{x}" is)
    w <- .tr_whole(as.character(unclass(x)), env, shadow)
    if (w$hit && is.null(w$value)) return(NULL)
    return(tfl_r(.tr_text(as.character(unclass(x)), env, shadow, r = TRUE)))
  }
  if (is.character(x) && is.null(attributes(x))) {
    if (length(x) == 1L) {
      w <- .tr_whole(x, env, shadow)
      return(if (w$hit) w$value else .tr_text(x, env, shadow, r = r))
    }
    parts <- lapply(x, function(e) {
      w <- .tr_whole(e, env, shadow)
      if (w$hit) w$value else .tr_text(e, env, shadow, r = r)
    })
    # (a whole value that is a list, listing_col calls, stays a list)
    if (!any(vapply(parts, is.list, NA))) return(unlist(parts))
    return(do.call(c, lapply(parts, function(v) {
      if (is.null(v)) NULL else if (is.list(v) && is.null(names(v))) v else as.list(v)
    })))
  }
  if (!is.list(x)) return(x)
  if (!is.null(names(x)) && all(nzchar(names(x)))) {
    out <- x
    for (k in names(x)) {
      # (the keys whose text is R, a data or analysis row's `derive` among them; a
      # template's own `derive` is a text maker, not R)
      rk <- if (in_rows) r || k %in% c(.tr_r_keys, .tr_row_r_keys()) else if (identical(k, "derive")) FALSE else r || k %in% .tr_r_keys
      v <- .tr_fill(x[[k]], env, shadow, r = rk, in_rows = k %in% c("data", "analysis"))
      if (is.null(v)) out[[k]] <- NULL else out[[k]] <- v
    }
    if (!length(out) && length(x)) return(NULL)
    return(out)
  }
  out <- list()
  for (e in x) {
    if (is.character(e) && length(e) == 1L && is.null(attributes(e))) {
      w <- .tr_whole(e, env, shadow)
      if (w$hit) {
        v <- w$value
        if (is.null(v)) next
        if (is.list(v) && is.null(names(v))) {
          out <- c(out, v)
        } else if (is.atomic(v) && length(v) != 1L) {
          out <- c(out, as.list(v))
        } else {
          out <- c(out, list(v))
        }
        next
      }
    }
    v <- .tr_fill(e, env, shadow, r = r, in_rows = in_rows)
    if (!is.null(v)) out <- c(out, list(v))
  }
  out
}

# The cards left once the params are filled, a card whose arguments all
# resolved to nothing dropped, its id and when with it (the chain's
# replacement by id has already happened, R/tpl_chain.R .cards_over()); the
# reserved keys are .card_reserved, the ones .card_split() sets aside.
.tr_cards_drop <- function(cards) {
  if (!is.list(cards) || !is.null(names(cards))) return(cards)
  keep <- vapply(cards, function(card) {
    !(is.list(card) && !is.object(card) && !is.null(names(card)) && length(card) &&
        all(names(card) %in% .card_reserved))
  }, NA)
  lapply(cards[keep], function(card) {
    # (a named plot, `- box: [items]`: its items too)
    fn <- if (is.list(card) && !is.object(card)) setdiff(names(card), .card_reserved)
    if (length(fn) == 1L && .is_plot_items(card[[fn]])) card[[fn]] <- .tr_cards_drop(card[[fn]])
    card
  })
}

# The definitions of a chain that are its style (root first, up to the
# last style definition, attr(, "style"): its page and look styles)
.chain_styles <- function(def) {
  ch <- as.character(attr(def, "chain") %||% character())
  st <- attr(def, "style")
  if (!is.character(st) || length(st) != 1L || is.na(st)) return(character())
  # (several styles, "<a>+<b>" (.tpl_chain_style()): the chain up to the last)
  at <- if (st %in% ch) match(st, ch) else match(strsplit(st, "+", fixed = TRUE)[[1L]], ch)
  if (anyNA(at)) return(character())
  ch[seq_len(max(at))]
}

# A page with the values the definitions `drop` set (by `from`, P13:
# page key -> definition, .page_from_over()) left out: a setting's
# argument, a band's block or line; a key that says nothing (`~`) is no
# value.  NULL when nothing is left.
.page_from_drop <- function(page, from, drop) {
  if (!is.list(page) || !length(page)) return(NULL)
  set_by <- function(key) {
    f <- if (key %in% names(from)) from[[key]] else NA_character_
    !is.na(f) && f %in% drop
  }
  out <- list()
  for (k in names(page)) {
    v <- page[[k]]
    if (is.null(v)) next
    if (!is.list(v) || inherits(v, "tfl_unset") || (!k %in% .page_bands && !.is_map(v))) {
      if (!set_by(k)) out[k] <- list(v)
      next
    }
    # (a band's lines as written, a sequence or by number, when all are kept)
    w <- if (k %in% .page_bands && is.null(names(v))) .page_lines_norm(v) else v
    keep <- !vapply(names(w), function(a) is.null(w[[a]]) || set_by(paste0(k, ".", a)), NA)
    if (all(keep)) out[[k]] <- v else if (any(keep)) out[[k]] <- w[keep]
  }
  if (length(out)) out
}

# A report's analysis row of a template item's id says the item's object name
# (`name:`): the template names its objects, a report does not change them
# (SR1538).  A row of an id the template has not is the report's own item and
# keeps any name; so does a `name:` the template's item has itself.
.tr_own_name_stop <- function(tpl_rows, own_rows, who) {
  id_of <- function(e) if (is.list(e) && !is.object(e)) as.character(unlist(e[["id"]]) %||% NA_character_)[1L] else NA_character_
  tpl_ids <- vapply(tpl_rows, id_of, "")
  for (r in own_rows) {
    id <- id_of(r)
    if (is.na(id) || !id %in% tpl_ids || !is.list(r) || is.null(r[["name"]]) || .tpl_is_unset(r[["name"]])) next
    mine <- paste(as.character(unlist(r[["name"]])), collapse = ", ")
    theirs <- tpl_rows[[match(id, tpl_ids)]][["name"]]
    if (identical(mine, paste(as.character(unlist(theirs)), collapse = ", "))) next
    stop(sprintf(paste0("%s: analysis %s is the template's: its name is the template's ",
                        "(remove `name: %s`, or give your own card another id)."), who, id, mine),
         call. = FALSE)
  }
  invisible()
}
