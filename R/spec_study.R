# The study's files of the YAML spec, and the layering of a report over its
# defaults (design: _archive/spec-format-redesign-2026-10-14.md, 3.2-3.4).
#
#   study.yml                 the study: id, title ..., keys, setup
#   spec/data.yml             datasets, populations (the data catalog)
#   spec/defaults.yml         the whole study's things (codelists, force ...),
#                             then a block a step (data, content, page): what
#                             every report starts from (`defaults:`) and the
#                             named sets a report picks (`styles:`, `style:`)
#   spec/toc.yml              the reports in order
#   spec/outputs/**/*.yml     one report a file (or several, `outputs:`)
#   spec/series/<series>/     the study's copy of a series and of the templates
#                             its reports use (tfl_copy_templates())
#
# A report file says only what differs from the layers it extends.  The
# layering is here: maps merge by key (an `!unset` removes the key), the
# content's items of one function replace the defaults' items of that
# function, and the rest of the defaults stay in their order.

#' Read a study's YAML spec
#'
#' `tfl_read_study_spec()` reads the study-level files (every one optional)
#' and `tfl_read_outputs()` the report files under `spec/outputs/`
#' (subfolders too; a file with `outputs:` holds several).  An id in two
#' files stops the read.  A `spec/codelists.yml` is not read (a code list is
#' the study's, `codelists:` in `spec/defaults.yml`, or a report's), with a
#' message.
#'
#' `spec/defaults.yml` `force:` holds what every report of the study uses,
#' whatever a layer, a template or the report says (canon 1.33): only the
#' rounding, `force: {content: [{plan_digits: {rounding: sas}}]}` (`sas`, a
#' half away from zero, or `r`, a half to even), written
#'
#' ```yaml
#' force:
#'   content:
#'     - plan_digits: {rounding: sas}
#' ```
#'
#' Every report and ARD program's setup sets it (`options(rtfreporter.rounding
#' = , cards.round_type = )`); a table's own `plan_digits(rounding = )` of
#' another value, or its `!unset`, is warned of and takes the forced value
#' ([tfl_resolve_output()]).  Any other step or card under `force:` stops;
#' so do the old places of the rounding, study.yml's `settings: rounding`
#' and a `plan_digits: {rounding: }` card in `defaults.yml`'s `content:
#' defaults:` or a set of its `content: styles:`.
#'
#' `spec/defaults.yml` holds the study's code lists and its ADaM metadata,
#' two things kept apart:
#'
#' * `codelists:` the study's code lists for display, by name (`SEX: [{value:
#'   F, label: Female}, ...]`; the lists of value-level metadata too).  A
#'   report or a template refers to one by its name, in R (a content
#'   argument `!r study$codelists$SEX`, as a `tflspec_v1/tflspec_summary`
#'   report's `value_labels` names `SEX`, `RACE`, `ETHNIC` and `AGEGR1`); a
#'   reference to a list the study has not got is left out when the report is
#'   resolved.  No list reaches a report through `extends:`: a report's code
#'   lists are its own (`codelists:` in its file).  A report's list of a variable is written
#'   in place (`SEX: [{value: F, label: Female}, ...]`) or names one of the
#'   study's lists: `SEX: {list: SEX}` (all its codes, in its order) or `SEX:
#'   {list: SEX, codes: [M, F]}` (those codes, in the order written).  The
#'   labels are the study's list's, and the programs are written as from the
#'   same list written in place ([tfl_resolve_output()]); a list the study
#'   has not got, or a code its list has not got, stops there, naming the
#'   report, the variable and the list.  The sheets keep the reference in the
#'   codelists sheet's `list` column ([tfl_sheets_from_yaml()]).
#' * `adam_meta:` the ADaM metadata in the shape [tfl_read_define()] gives
#'   (until a define is read): each part a list of rows, `variables: [{dataset:
#'   ADSL, variable: SEX, codelist: CL.SEX}, ...]` (the code list's OID) and
#'   `codelists: [{codelist: CL.SEX, name: Sex, value: F, decode: Female,
#'   order: 1}, ...]` (a value a row); `datasets:`, `external:` and
#'   `value_level:` may be given too.  A row may give any column of the
#'   define's table, the others are `NA`.  A part or a column the define does
#'   not have stops the read, as do a variable or a value given twice and a
#'   variable whose code list is not there.  Under study.yml's `settings:
#'   adam_levels: define_xml` or `define_spec` `study$adam` gets the levels of
#'   the code lists it maps to each dataset's variables, and of those only
#'   ([tfl_study_setup_code()]); a value that reads as yes or no in YAML (`Y`,
#'   `N`) is written in quotes.
#'
#' `spec/defaults.yml` is written by step (canon 11-28 CANON-1, 11-29).
#' First what the whole study has: `codelists:`, `adam_meta:`,
#' `figure_style:`, `options:` (rtfreporter's and tflspec's options by
#' name, `rtfreporter.*`, `tflspec.*`), `force:` and `ard_statistics:`.
#' Then the study's page sets, `styles:`, each complete (`<name>: page:`:
#' every page setting and the fixed lines of the bands; copy one of
#' [tfl_styles()] and change it): study.yml's `settings: style` picks the
#' study's, a report's `style:` another.  Then a block a step: `data:` and
#' `content:`, each the study's default for that step (`defaults:`) and
#' its named sets (`styles:`, by name), a set only what differs from the
#' step's default; `page:`, only what the study changes over every page
#' set (`defaults:`, a footer line, a header line ...; `!unset` takes one
#' away):
#'
#' ```yaml
#' styles:
#'   standard:                  # the study's page set, complete
#'     page:
#'       rtf_tables: {auto_section: true}
#'       header:
#'         first:
#'           - {left: "{COMPANY}", right: "Page {PAGE} of {TOTAL_PAGES}"}
#'           - {center: "{OUTPUT_TITLE}"}
#' content:
#'   defaults:                  # what every table starts from
#'     - normalize_ard: {}
#'   styles:
#'     standard:                # the table look that goes with the set
#'       - plan_style: {font_size_half_points: 16}
#' page:
#'   defaults:                  # the study's changes, over every set
#'     footer:
#'       last:
#'         '1': {left: "Source: XYZ-001"}
#' ```
#'
#' A report's `style: <name>` picks the page set of that name (the
#' study's, its copied series' -- `spec/series/<series>/series.yml`
#' `styles:` --, else a built-in one) and the data and content steps' sets
#' of that name (a step that has none does nothing: a name of the
#' content step only leaves the page the study's default set's).  A
#' report's page is
#' the set's < the study's `page: defaults:` < the template's < the
#' report's < the force; its data and content the step's default < the
#' set < the template < the report < the force.  Nothing else is read at
#' the top: a key the list has not, and an old form (a page set's
#' `content:` or `data:` part, `content:` holding the cards, `page:`
#' holding the page's keys, `page: styles:`, `ai:` -- study.yml's `ai:`
#' now --, `ard:` / `analysis:`, an option of another package or the
#' rounding's), stop with the classed error below, each saying where it
#' moved.
#'
#' @param dir The study folder (holds `study.yml` and `spec/`).
#' @param skip_bad `TRUE` to leave out a report file that cannot be read, with a
#'   warning naming it (`tfl_read_outputs()`); `FALSE` (default) to stop there.
#' @return `tfl_read_study_spec()`: a list of class `tfl_study_spec` --
#'   `study` (`study.yml`, its `tokens:` the study's tokens), `data`,
#'   `defaults` (each step's study default, a layer: `data`, `content`,
#'   `page`, the study's page -- what it changes over every page set, an
#'   `!unset` kept --, empty when it writes none), `force`
#'   (`defaults.yml`'s `force:`: `content`, the one
#'   `plan_digits(rounding = )` item; empty when the study forces none),
#'   `codelists` (the study's code lists by name, each a
#'   character vector of the codes in order, named by the code when the list
#'   has labels: `c(F = "Female", M = "Male")`), `adam_meta` (a
#'   `tfl_define`, its tables empty when `defaults.yml` has no `adam_meta:`),
#'   `styles` (the study's named sets by name, a report picks one with
#'   `style:`: each holds `page`, the page set of that name, complete --
#'   its keys a closed list --, `NULL` when the study has none of that name
#'   (a series' is the page then; with none, the page step chooses nothing
#'   and the page is the study's default set's), and the data and
#'   content steps' sets of that name, `data` and `content`, what differs
#'   from each step's default; a set may not take the name of a built-in
#'   one; `<name>: {}` holds the name alone, no page set),
#'   `series_styles` (the copied series' page sets by name, each the pages
#'   of that name by series: read once, with the study, so a study in
#'   memory resolves as read; a report on a series' template takes its own
#'   series' set of a name two series share),
#'   `figure_style`
#'   (`defaults.yml`'s `figure_style:`: the study's figure style standard,
#'   tflspec's built-in one for a part it does not give),
#'   `toc`, `dir`.  A `spec/patterns/` file stops the read (an old form:
#'   a page is a page set, `styles: <name>: page:`).
#'   `tfl_read_outputs()`: a named list of `tfl_output`, by id.
#'
#'   The keys a file takes are a closed list (spec-keys-v2): a key of
#'   `study.yml` (its top level, `settings:`, `ai:`, `keys:`), a report file
#'   or `defaults.yml` (its top level, a step's block, `options:`, `force:`)
#'   that the list does not have stops the
#'   read, every such key of the read in one error of class
#'   `tflspec_spec_keys` (fields `file`, `keys`, `problems`: a row a key,
#'   with what to write instead; for `tfl_read_study_spec()` also `spec`,
#'   the study read with those keys left out).  [tfl_check_spec()] gives
#'   them as rows.  The study read beside such a stop has the attribute
#'   `defaults_stopped`, the top-level keys of `defaults.yml` it stopped on:
#'   [tfl_write_study_part()] keeps those blocks of the file as they are.
#' @examples
#' d <- system.file("extdata", "spec-yaml", package = "tflspec")
#' s <- tfl_read_study_spec(d)
#' names(s$defaults$content)
#' @export
tfl_read_study_spec <- function(dir) {
  if (!dir.exists(dir)) stop("tfl_read_study_spec(): no folder ", dir, call. = FALSE)
  # (every key the study's files do not take, gathered: one stop, the study
  # read without them beside it, R/spec_keys.R)
  r <- .spec_keys_collect(.read_study_spec(dir))
  if (NROW(r$problems)) .spec_keys_stop(r$problems, spec = r$value)
  r$value
}

# tfl_read_study_spec()'s read (its keys' problems raised: .spec_keys_raise())
.read_study_spec <- function(dir) {
  spec <- .spec_dir(dir)
  rd <- function(f) {
    if (!file.exists(f)) return(NULL)
    y <- .yaml_read(f, handlers = .yaml_handlers())
    if (is.null(y)) list() else y
  }
  study <- rd(file.path(dir, "study.yml"))
  if (!is.null(study$tokens) && !.is_map(study$tokens)) {
    stop("tfl_read_study_spec(): study.yml: tokens: is a map ({NAME: text}).", call. = FALSE)
  }
  # (a folder with no study.yml reads as the current form)
  # (what the spec holds: study.yml without the keys it does not take)
  if (!is.null(study)) {
    study <- .study_yml_form_check(study, normalizePath(dir, "/", mustWork = FALSE),
                                   file.path(dir, "study.yml"))
  }
  # (a pattern file is an old form: canon 11-12 :380, :433)
  pat_files <- list.files(file.path(spec, "patterns"), "\\.ya?ml$")
  if (length(pat_files)) {
    .old_form_stop("patterns_dir", "tfl_read_study_spec(): spec/patterns/",
                   was = sprintf("%s (a pattern file)", paste(pat_files, collapse = ", ")))
  }
  dflt <- rd(file.path(spec, "defaults.yml"))
  # (its keys a closed list, an old form among them: every one it does not
  # take raised, the rest read; R/spec_keys.R)
  p <- .defaults_yml_key_problems(dflt)
  .spec_keys_raise(p)
  dflt <- .defaults_yml_clean(dflt, p)
  steps <- .defaults_steps_read(dflt)
  if (file.exists(file.path(spec, "codelists.yml"))) {
    message("spec/codelists.yml is not read: a code list is the study's or a report's ",
            "(`codelists:` in spec/defaults.yml or the report's file).")
  }
  # a study defines reports, not templates (a report's own args and cards
  # say what differs); the templates its reports use are copied, whole, into
  # spec/series/<series>/ (tfl_copy_templates())
  if (dir.exists(file.path(spec, "templates"))) {
    stop("tfl_read_study_spec(): spec/templates/ is not read: a study defines reports, not ",
         "templates. A report that differs from a template changes its arguments or adds ",
         "cards after the template's; remove the folder. The templates a study uses are ",
         "copied into spec/series/<series>/ (tfl_copy_templates()).", call. = FALSE)
  }
  out <- structure(list(
    study = study,
    data = .calls_in(rd(file.path(spec, "data.yml")) %||% list()),
    # (each step's study default, the layer `extends: defaults` lays; the
    # study's code lists are not a layer's: a report refers to them by
    # name, study$codelists, and none reaches it through extends:)
    defaults = steps$defaults,
    # what every report uses, whatever a layer or the report says: the
    # rounding (defaults.yml's force:, canon 1.33; R/spec_force.R)
    force = .force_read(dflt$force, "spec/defaults.yml"),
    codelists = .study_codelists_read(dflt$codelists),
    adam_meta = .adam_meta_read(dflt$adam_meta, "defaults.yml"),
    # (the named sets, by name: the page set of that name, complete, and
    # the data and content steps' sets of that name, what differs from the
    # step's default)
    styles = steps$styles,
    # (its copied series' page sets, by name: read once, here)
    series_styles = .study_series_styles(dir),
    # the figure style standard the study keeps (defaults.yml's figure_style:)
    figure_style = dflt$figure_style %||% list(),
    toc = rd(file.path(spec, "toc.yml")) %||% list(),
    # rtfreporter's options for every program of the study (defaults.yml's
    # options:, by rtfreporter's names: rtfreporter.png_device ...)
    options = dflt$options %||% list(),
    dir = normalizePath(dir, "/", mustWork = FALSE)),
    class = "tfl_study_spec",
    # (the top-level keys of defaults.yml the read stopped on: a writer of
    # the study read without them keeps the file's blocks, .defaults_keep_blocks())
    defaults_stopped = if (NROW(p)) unique(sub(": .*$", "", p$key)))
  out
}

# spec/ of a study folder, or the folder itself when it is a spec folder
# (the fixtures: defaults.yml beside outputs/)
.spec_dir <- function(dir) {
  if (dir.exists(file.path(dir, "spec"))) file.path(dir, "spec") else dir
}

# the defaults file as a layer: content items marked `from`, the
# rest (data, page) as plain lists with calls resolved.  A layer has no code
# lists (`codelists` is always empty): the study's are study$codelists, by
# name, and a report's are its own.
.layer_from_list <- function(y, from) {
  if (is.null(y)) y <- list()
  items <- if (inherits(y$content, "tfl_r")) y$content else {
    its <- lapply(y$content %||% list(), .item_from_list)
    lapply(its, function(it) { it$from <- from; it })
  }
  # (the study's rounding is its force, not a layer's card: canon 11-10 :369)
  .layer_rounding_gone(items, from)
  list(data = .calls_in(y$data %||% list()), codelists = list(),
       content = items, page = .calls_in(y$page %||% list()))
}

#' @rdname tfl_read_study_spec
#' @export
tfl_read_outputs <- function(dir, skip_bad = FALSE) {
  out_dir <- .outputs_dir(dir)
  files <- list.files(out_dir, "\\.ya?ml$", recursive = TRUE, full.names = TRUE)
  outs <- list()
  where <- character()
  for (f in files) {
    # (`skip_bad`: a file that cannot be read is left out with a warning,
    # so that one report's broken file stops no other -- tfl_check_spec()
    # and the AI's check say which file it is)
    r <- if (isTRUE(skip_bad)) {
      tryCatch(tfl_read_output(f), error = function(e) {
        warning(sprintf("tfl_read_outputs(): %s is left out, it cannot be read: %s",
                        basename(f), conditionMessage(e)), call. = FALSE)
        NULL
      })
    } else tfl_read_output(f)
    if (is.null(r)) next
    if (inherits(r, "tfl_output")) r <- list(r)
    for (o in r) {
      if (o$id %in% names(outs)) {
        stop("tfl_read_outputs(): the report ", o$id, " is in two files: ",
             where[[o$id]], " and ", f, ".", call. = FALSE)
      }
      outs[[o$id]] <- o
      where[[o$id]] <- f
    }
  }
  outs
}

# -- layering ---------------------------------------------------------------

#' A report over the layers it extends
#'
#' `tfl_resolve_output()` puts a report's own file over the layers its
#' `extends` names (`defaults`), nearest last.  The
#' page has no file layer: it is the report's page configuration (the page
#' set its `style:` picks, complete, with the study's `spec/defaults.yml`
#' `page: defaults:` over it) under the template's and the report's own
#' `page:`, with
#' the study's `tokens:` (`study.yml`) under the report's tokens; a band
#' prints the configuration's `first` lines, then the body lines (the
#' report's, by number), then the configuration's `last` lines, and the
#' resolved `page:` holds each band's lines in that order.  Maps
#' (`tokens`, `codelists`, a call's arguments)
#' merge by key, and an [tfl_unset()] removes the key.  In `content`, the
#' report's items of one function replace every item of that function in
#' the layers below, in the place the first of them had; a function the
#' report does not have keeps the layers' items; a function only the
#' report has goes after them.  The `content` of `defaults` is a table's
#' (normalize_ard, the digits ...): a figure or a listing takes its other
#' parts (`data`, `codelists`), not its content.
#' `extends: none` uses no layer.  The report's style (`style: compact`:
#' the page set of that name, the study's, a series' or a built-in one,
#' and the data and content steps' sets of that name; the study's
#' `settings.style`, else `tfl_standard`, when it names none) is the
#' nearest layer below its own: its data, its content -- every kind its
#' cards fit, a listing its layout's cards ([tfl_styles()]) -- and its
#' page, with the study's `page: defaults:` over it.  A
#' template SPEC (`template: {name, args}`) puts the template's items
#' ([tfl_template_expand()], marked `template:<name>`) between the layers
#' and the report's own -- for a template whose set holds its `extends`
#' ([tfl_template()]), all of them over the style set its `style` names
#' and the files each step of `extends` names ([tfl_output_extends()]),
#' with what a parameter's stop value turns off ([tfl_param()]`(maps_to =
#' )`) taken out of those; for a template not yet migrated, its look
#' (plan_style, the widths, the rows a page ...) under the study's layers,
#' which say the look and win -- and
#' its `analysis:` under the report's (an entry of the report's replaces the
#' template's of the same id); a template parameter that says where its
#' study default is takes it from the layers when the SPEC does not give
#' it, and a SPEC value over a different one says so.  Each item's
#' `from` says where it came from.  The result holds no `tfl_unset`.  Over
#' all of them, the study's force (`spec/defaults.yml` `force:`, canon
#' 1.33): a table's `plan_digits(rounding = )` of another value than the
#' forced one, or an `!unset` of it, is warned of (a warning of class
#' `tflspec_force_over`, which [tfl_check_spec()] lists) and takes the
#' forced value; a listing or a figure is left as it is.
#'
#' @param output A `tfl_output` as read from its file.
#' @param study A `tfl_study_spec` (its `defaults` and `styles`).
#' @param provenance `TRUE` to say where each content item's arguments come
#'   from: each item gets `arg_from` (a named character vector, one an
#'   argument: `"own"`, `"defaults"`, `"style:<name>"` or `"template:<name>"`; a verb whose
#'   `...` is named, such as `plan_cells()`, by top-level key, any other verb
#'   one layer's whole) and `below` (the same verb's item with the report's
#'   own layer left out, `NULL` when no layer has it: what a revert goes
#'   back to).  `FALSE` (default): the items as they are.
#' @return The `tfl_output`, resolved (attribute `resolved` = `TRUE`).
#' @examples
#' d <- system.file("extdata", "spec-yaml", package = "tflspec")
#' s <- tfl_read_study_spec(d)
#' out <- tfl_resolve_output(tfl_read_outputs(d)[["T-14-1-1"]], s)
#' vapply(out$content, function(it) paste(it$fn, it$from), "")
#' @export
tfl_resolve_output <- function(output, study, provenance = FALSE) {
  if (!inherits(output, "tfl_output")) stop("tfl_resolve_output(): `output` is a tfl_output.", call. = FALSE)
  if (!inherits(study, "tfl_study_spec")) stop("tfl_resolve_output(): `study` is a tfl_study_spec.", call. = FALSE)
  # a series template (`<series>/<template>`): its code SPEC, resolved as
  # any report from there
  # (a code list that refers to the study's, `{list: SEX}`: its rows, the
  # study's codes and labels, as a list written in place has them -- before
  # a template reads the report's lists)
  output$codelists <- .codelists_refs(output$codelists, study$codelists, output$id,
                                      "tfl_resolve_output()")
  series_tpl <- .series_tpl_name(output)
  output <- .series_as_code(output, study)
  # (a template with an `extends` in its set: the style its `style`
  # parameter names, resolved first)
  lb <- .tpl_layers_below(output, study)
  layers <- lb$layers
  acc <- lb$acc
  # a template SPEC: the template's items between the layers and the
  # report's own (its analysis: under the report's analysis:)
  tpl <- NULL
  if (!is.null(.tpl_spec_of(output))) {
    tpl <- .tpl_expand_for(output, study, lb, .merge_map(acc$codelists, output$codelists))
    acc <- list(data = list(), codelists = list(), content = list(), page = list())
    if (isTRUE(tpl$layered)) {
      # a template whose set has its `extends` (canon 1.27, the layers 1 < 2
      # < 3 < 4): the template's items (its look too) over the style set its
      # `style` names, over the files each step of `extends` names -- the
      # content step's none under `{content: none}`.  What a parameter's stop
      # value turns off (its `maps_to`) is taken out of those layers first.
      layers <- .tpl_strip_lower(layers, tpl$strip, tpl$x$content)
      tl <- list(data = tpl$x$data %||% list(), codelists = list(),
                 content = tpl$x$content, page = list())
      for (l in rev(c(list(tl), layers$layers))) acc <- .layer_over(acc, l)
      tpl$removed <- layers$removed
      layers <- c(list(tl), layers$layers)
    } else {
      # (a template not yet migrated, its set with no `extends`: the old
      # order -- its look (plan_style, the widths, the rows a page ...)
      # under the study's layers, which say the look and win, the rest over
      # them; until its batch)
      look <- vapply(tpl$x$content, .tpl_is_look, NA)
      tlook <- list(data = list(), codelists = list(), content = tpl$x$content[look], page = list())
      tl <- list(data = tpl$x$data %||% list(), codelists = list(),
                 content = tpl$x$content[!look], page = list())
      for (l in rev(c(list(tl), layers, list(tlook)))) acc <- .layer_over(acc, l)
      layers <- c(list(tl), layers, list(tlook))
    }
    output$ard <- .merge_ard(tpl$x$ard, output$ard)
    # a figure's design: its settings (`plot:`) under the report's own
    if (!is.null(tpl$x$plot)) output$plot <- .tpl_plot_over(tpl$x$plot, output$plot)
  }
  own <- list(data = output$data %||% list(), codelists = output$codelists,
              content = output$content, page = output$page)
  # (the report's own items as it wrote them, for the force: a content of
  # objects has the layers merged into its placed object below)
  own_said <- output$content
  # a figure template and the report's own data steps: the report's steps
  # (its data stage: the analysis set, the parameter, the records kept),
  # then the template's call steps (the fit and what the call makes from it)
  composed <- !is.null(tpl) && .tpl_composes(own$data, tpl$x)
  if (composed) own$data <- .tpl_compose_data(own$data, tpl$x, output$id, tpl$name)
  below <- acc$content
  if (.content_cards(own$content, output$kind)) {
    # content objects (canon 11-28): the layers' items go into each object
    # the page places (the layout's, else the last) that is of the report's
    # kind, as into a flat content; a helper object, and a listing placed
    # in a table report, is its own calls (R/page_objects.R)
    placed <- .placed_objects(output)
    own$content <- lapply(own$content, function(card) {
      if (!.content_is_object(card) || !card$fn %in% placed ||
          !identical(.card_kind(card, output$kind), output$kind %||% "table")) return(card)
      card$items <- .merge_content(below, .stub_keep_name(card$items, below))
      card
    })
    acc$content <- list()
  } else {
    own$content <- .stub_keep_name(own$content, below)
    if (!is.null(tpl)) own$content <- .hdr_keep_stub(own$content, below)
  }
  acc <- .layer_over(acc, own)
  # a series template's table: its ARD normalized first, as a catalog
  # template's is (.tpl_expand_for()), when no layer has the step (a study
  # whose layers have none, tfl_build_report() with no study)
  if (!is.null(series_tpl)) {
    acc$content <- .placed_tables_apply(acc$content, output, function(items)
      .tpl_normalize_first(items, "table", series_tpl))
  }
  if ((isTRUE(provenance) || !is.null(tpl)) && !inherits(acc$content, "tfl_r")) {
    prov <- .content_provenance(acc$content, output$content, layers, below)
    if (!is.null(tpl)) {
      # what the program writes after the template's call (the A use)
      r <- .tpl_rest(prov, tpl$name, tpl$x$content, layered = isTRUE(tpl$layered))
      # (a report's own data: the call's data step is the template's --
      # unless the report's steps come before the template's call steps)
      # (a figure's call draws the template's layers: none of them replaced)
      # (the report's analysis set on its data, `data: {population: SAF}`,
      # is no data of its own: the template's data says the same set, A2)
      own_data <- if (is.list(own$data) && !is.null(names(own$data))) {
        own$data[setdiff(names(own$data), "population")]
      } else own$data
      ok <- r$ok && (!length(own_data) || composed) &&
        (!identical(output$kind, "figure") || !length(intersect(
        vapply(r$items, `[[`, "", "fn"), vapply(tpl$x$content, `[[`, "", "fn"))))
      attr(output, "template") <- list(name = tpl$name, args = tpl$args, study = tpl$study,
                                       study_keys = tpl$study_keys,
                                       items = tpl$x$content, rest = r$items, ok = ok,
                                       layered = isTRUE(tpl$layered),
                                       plot = tpl$x$plot, call_steps = tpl$x$call_steps,
                                       extends = .extends_compact(lb$extends),
                                       style = lb$style_name, removed = tpl$removed,
                                       routes = .tpl_routes(tpl, lb, output, prov))
    }
    if (isTRUE(provenance)) acc$content <- prov
  }
  output$data <- if (length(acc$data)) acc$data else output$data
  # (the report's own code lists: no layer gives one)
  output$codelists <- .codelists_read(acc$codelists, own$codelists, output)
  if (!is.null(tpl$x$codelists)) output$codelists <- .tpl_add_codelists(acc$codelists, tpl$x$codelists)
  output$content <- .cards_apply(acc$content, output$kind,
                                 function(items) .any_label_default(items, output, study))
  # the study's code lists the content names (study$codelists$SEX): one the
  # study has not got is taken out (a template's default may name one); the
  # lists go with the report, for the package's runners, which have no setup
  # to make `study`.  The report's own references are checked, not taken
  # out in silence: tfl_check_spec() (tfl_check_study_refs()).
  output$content <- .cards_apply(output$content, output$kind,
                                 function(items) .study_refs_prune(items, names(study$codelists)))
  attr(output, "study_codelists") <- study$codelists %||% list()
  output$content <- .cards_apply(output$content, output$kind,
                                 function(items) .listing_rows_default(items, output$kind, provenance))
  # the study's force (layer 5, canon 1.33): a table's own rounding takes
  # the forced one, warned of when it differs
  output$content <- .force_over(output$content, study, output, own = own_said)
  # the study's rounding: the setup's option, so the program leaves it out
  attr(output, "study_rounding") <- .study_rounding(study)
  # the study's format sets (settings.format_sets): plan_digits()' set names
  # opened, the parameters' sets of settings.params (R/format_sets.R)
  output <- .fmtsets_output(output, study)
  # the page: the report's configuration < the template < the report < force;
  # the study's tokens under the report's
  cfg <- (lb$style %||% .style_of(output, study))$page
  output$page <- .page_resolve(cfg, .study_tokens(study), own$page)
  output <- .page_font_to_plan(output)
  attr(output, "resolved") <- TRUE
  output
}

# The name of a report's series template (`<series>/<template>`), NULL for
# any other report
.series_tpl_name <- function(output) {
  ts <- tryCatch(.tpl_spec_of(output), error = function(e) NULL)
  if (!is.null(ts) && grepl("/", ts$name, fixed = TRUE)) ts$name
}

# `f` on a table report's items: on each table object the page places
# that reads the report's ARD (content objects, the objects the layers'
# items go into; not one whose `from:` is another object), else on the
# items; a figure's or a listing's content as it is
.placed_tables_apply <- function(content, output, f) {
  if (!identical(output$kind %||% "table", "table") || inherits(content, "tfl_r")) return(content)
  if (!.content_cards(content, output$kind)) return(f(content))
  placed <- .placed_objects(output)
  lapply(content, function(card) {
    if (.content_is_object(card) && card$fn %in% placed &&
        identical(.card_kind(card, output$kind), "table") &&
        (is.null(card[["input"]]) || identical(card[["input"]], "ard"))) card$items <- f(card$items)
    card
  })
}

# A table's items with normalize_ard first when none of them is one (the
# template's own step, marked as the template's)
.tpl_normalize_first <- function(items, kind, name) {
  if (!identical(kind %||% "table", "table") || inherits(items, "tfl_r")) return(items)
  if (any(vapply(items, function(it) identical(.schema_fn_name(it$fn %||% ""), "normalize_ard"), NA))) {
    return(items)
  }
  c(list(tfl_item("normalize_ard", list(), from = paste0("template:", name))), items)
}

# Is a content a table's or a listing's content objects (`{name, from,
# calls}`, R/page_objects.R)?
.content_cards <- function(content, kind) {
  !inherits(content, "tfl_r") && !identical(kind, "figure") && .content_has_objects(content)
}

# `f` on a content's items: on each object's calls when it holds objects
# (a table's or a listing's), else on the items
.cards_apply <- function(content, kind, f) {
  if (!.content_cards(content, kind)) return(f(content))
  lapply(content, function(card) {
    if (.content_is_object(card)) card$items <- f(card$items)
    card
  })
}

# A report's own plan_stub with no `name` keeps the name of the plan_stub it
# replaces from the layers below (the study's, `row_label`): a plan_stub item
# replaces that one as a whole, and the stub column would be called by its
# columns' names, so `plan_columns(widths = )` could not name it.  A name the
# report writes wins; with no plan_stub below, nothing changes.  Only `name`.
.stub_keep_name <- function(own, below) {
  if (inherits(own, "tfl_r") || inherits(below, "tfl_r") || !length(own)) return(own)
  is_stub <- function(it) identical(it$fn, "plan_stub")
  b <- Filter(is_stub, below)
  nm <- if (length(b)) b[[1L]]$args$name
  if (is.null(nm)) return(own)
  for (i in which(vapply(own, is_stub, NA))) {
    if (is.null(own[[i]]$args$name)) own[[i]]$args$name <- nm
  }
  own
}

# A report's own plan_col_header over a template's (not a study layer's:
# the item below must be the template's) with no cell for the template's
# stub column (a cell whose `cols` is not .values) keeps the template's stub
# cells, and an empty .values cell for a line only the stub then has.  Any
# stub cell of the report, even an empty one, replaces the item as before.
.hdr_keep_stub <- function(own, below) {
  if (inherits(own, "tfl_r") || inherits(below, "tfl_r") || !length(own)) return(own)
  cell_cols <- function(h) unlist(lapply(h, function(c) as.character(unlist(c$cols))))
  tpl <- Filter(function(it) identical(it$fn, "plan_col_header") &&
                  startsWith(it$from %||% "", "template:"), below)
  th <- if (length(tpl)) tpl[[1L]]$args$header
  stub <- Filter(function(c) !all(as.character(unlist(c$cols)) == ".values"), th)
  if (!length(stub)) return(own)
  for (i in which(vapply(own, function(it) identical(it$fn, "plan_col_header"), NA))) {
    h <- own[[i]]$args$header
    if (!length(h) || any(cell_cols(h) %in% cell_cols(stub))) next
    lines <- setdiff(vapply(stub, function(c) as.character(c$line), ""),
                     vapply(h, function(c) as.character(c$line), ""))
    own[[i]]$args$header <- c(stub, h, lapply(lines, function(l) list(line = l, cols = ".values")))
  }
  own
}

# Each resolved item's provenance, argument by argument (`arg_from`: "own",
# "defaults", "style:<name>" ..., in the order of its args), and `below`: the
# same verb's item with the report's own layer left out (the k-th of that
# verb), NULL when no layer has it.  A named-dots verb (plan_cells ...)
# takes each top-level key from the nearest layer that has it; any other
# verb is one layer's whole.
.content_provenance <- function(items, own, layers, below) {
  own <- if (inherits(own, "tfl_r")) list() else own %||% list()
  # the layers from the nearest: the report's own, then `extends` in order
  stack <- c(list(own), lapply(layers, function(l) {
    c <- l$content
    if (inherits(c, "tfl_r")) list() else c %||% list()
  }))
  below <- if (inherits(below, "tfl_r")) list() else below
  seen <- list()
  for (i in seq_along(items)) {
    it <- items[[i]]
    k <- (seen[[it$fn]] %||% 0L) + 1L
    seen[[it$fn]] <- k
    keys <- names(it$args) %||% character()
    if (.arg_keyed(it$fn, items) && length(keys)) {
      from <- vapply(keys, function(key) {
        for (layer in stack) {
          hit <- Filter(function(x) identical(x$fn, it$fn) && key %in% names(x$args), layer)
          if (length(hit)) return(hit[[1L]]$from %||% "own")
        }
        it$from %||% "own"
      }, "")
    } else {
      from <- rep(it$from %||% "own", length(keys))
    }
    it$arg_from <- stats::setNames(from, keys)
    same <- Filter(function(x) identical(x$fn, it$fn), below)
    it$below <- if (length(same) >= k) same[[k]] else NULL
    items[[i]] <- it
  }
  items
}

# The layers a report extends (nearest first): its style (the look it
# picks, `style:`, the sets of that name in the steps), then the files of `extends`; and
# their content, data, code lists and page put together (the farthest first).
# Each part is laid by its step's files (tfl_output_extends()): a file only
# some steps name keeps only their parts.  `range`: the content a study
# reference reads (the style set's and the content step's files', merged);
# none when the content step lays nothing (`{content: none}`: every content
# reference takes its fallback, canon 1.32).
.layers_below <- function(output, study, style = "output") {
  ext <- .extends_of(output)
  files <- unique(c(ext$content, ext$data, ext$page))
  layers <- lapply(files, function(nm) {
    l <- .layer_of(nm, study)
    # the defaults' content is a table's: not a figure's or a listing's layers
    if (identical(nm, "defaults") && !identical(output$kind, "table")) l$content <- list()
    # the page step has no file layer: its configuration is the style set's
    l$page <- list()
    for (part in names(.extends_part_step)) {
      if (!nm %in% ext[[.extends_part_step[[part]]]]) l[part] <- list(list())
    }
    l
  })
  # (`style`: "output", the report's own `style:`; or the set a template's
  # `style` parameter names, NULL for none)
  st <- if (identical(style, "output")) .style_of(output, study) else style
  if (!is.null(st)) layers <- c(list(st), layers)
  acc <- list(data = list(), codelists = list(), content = list(), page = list())
  if (length(unique(ext[c("data", "content", "page")])) == 1L) {
    for (l in rev(layers)) acc <- .layer_over(acc, l)
  } else {
    # (the steps name their files in other orders: each part in its own)
    for (part in names(acc)) {
      chain <- ext[[.extends_part_step[[part]]]]
      ls <- c(if (!is.null(st)) list(st), layers[match(chain, files) + !is.null(st)])
      a <- list(data = list(), codelists = list(), content = list(), page = list())
      for (l in rev(ls)) a <- .layer_over(a, l)
      acc[[part]] <- a[[part]]
    }
  }
  list(layers = layers, acc = acc, style = st, extends = ext,
       range = if (length(ext$content)) acc$content else list())
}

# ---- extends: what a report lays under it, step by step ---------------------

# The steps a report is made in (canon 1.32), which `extends` may name one
# by one; and the step each part of a layer goes with (`codelists` is
# always empty in a layer; `analysis` lays nothing yet, defaults.yml has no
# `analysis:`)
.extends_steps <- c("data", "analysis", "content", "page")
.extends_part_step <- c(data = "data", codelists = "data", content = "content", page = "page")

# `extends` as written, checked: NULL (not written); the files, nearest
# first ("defaults"), or "none"; or a map by step, each
# step such a value.  The files as a character vector; a map's steps too.
.extends_value <- function(x, who) {
  if (is.null(x)) return(NULL)
  bad <- sprintf(paste0("%s: `extends` is the files laid under the report (\"defaults\"), ",
                        "\"none\", or a map by step ({content: none}; the steps: %s)."),
                 who, paste(setdiff(.extends_steps, "page"), collapse = ", "))
  # (a pattern is an old form: canon 11-12 :342, :380)
  pat <- grep("^patterns/", as.character(unlist(x)), value = TRUE)
  if (length(pat)) .old_form_stop("extends_pattern", who, was = sprintf("`extends: %s`", pat[1L]))
  files <- function(v) {
    v <- if (is.list(v) && is.null(names(v))) unlist(v) else v
    is.character(v) && length(v) > 0L && !anyNA(v) && all(nzchar(v))
  }
  if (is.list(x) && length(x) && !is.null(names(x))) {
    if ("page" %in% names(x)) {
      stop(sprintf(paste0("%s: `extends` has no step page: the page comes from the page ",
                          "configuration (styles:), picked with `style:`, with the study's ",
                          "`page: defaults:` over it."), who), call. = FALSE)
    }
    if ("ard" %in% names(x)) .old_form_stop("extends_ard", who)
    unknown <- setdiff(names(x), .extends_steps)
    if (length(unknown) || !all(nzchar(names(x))) || anyDuplicated(names(x))) {
      stop(sprintf("%s: `extends` has no step %s; the steps: %s.", who,
                   paste(sQuote(unknown, FALSE), collapse = ", "),
                   paste(setdiff(.extends_steps, "page"), collapse = ", ")), call. = FALSE)
    }
    if (!all(vapply(x, files, NA))) stop(bad, call. = FALSE)
    return(lapply(x, function(v) as.character(unlist(v))))
  }
  if (!files(x)) stop(bad, call. = FALSE)
  as.character(unlist(x))
}

# A template report's `extends: [defaults]` as every writer wrote it before
# a template's set held its `extends` (tfl_write_output() wrote the value
# tfl_read_output() filled in): read as not written, so a saved demog report
# keeps its output and a saved stf_t02_demog report its fixed content step.
# (Since demog's set is `[defaults]` (5b-2) the two read the same for every
# template but the stf_ family, where `[defaults]` stops.)  Pending
# decision of PR 5b-1: drop this, and such files take `[defaults]`.
.extends_old_constant <- function(x) {
  identical(as.character(unlist(x)), "defaults") && !(is.list(x) && !is.null(names(x)))
}

# A step's files from a written value ("none": none)
.extends_files <- function(v) if (identical(v, "none")) character() else v

# A written value as the files of each step (the four by name): a file
# list for every step, a map's steps their own, a step the map does not
# name `fallback`'s (a template report's map over its template's: Q1 of
# PLAN-5B), else `defaults`
.extends_norm <- function(x, fallback = NULL) {
  out <- stats::setNames(lapply(.extends_steps, function(s) fallback[[s]] %||% "defaults"),
                         .extends_steps)
  if (is.null(x)) return(out)
  # (an unnamed list, as a YAML sequence is read: the files)
  if (is.list(x) && is.null(names(x))) x <- as.character(unlist(x))
  if (!is.list(x)) return(stats::setNames(rep(list(.extends_files(x)), length(.extends_steps)),
                                          .extends_steps))
  for (s in names(x)) out[[s]] <- .extends_files(x[[s]])
  out
}

# The four steps' files as the shortest value that says them: one file
# list (or "none") when the steps agree, else a map of the steps that do
# not lay `defaults`
.extends_compact <- function(norm) {
  one <- function(f) if (length(f)) f else "none"
  if (length(unique(norm)) == 1L) return(one(norm[[1L]]))
  d <- Filter(function(s) !identical(norm[[s]], "defaults"), .extends_steps)
  lapply(norm[d], one)
}

# A written value as text: "defaults", "content: none; data: ..."
.extends_text <- function(x) {
  if (is.null(x)) return("(the template's)")
  if (!is.list(x)) return(paste(x, collapse = ", "))
  paste(sprintf("%s: %s", names(x), vapply(x, paste, "", collapse = ", ")), collapse = "; ")
}

# What a report extends, step by step: its own value, a step its map does
# not name its template's (the set's `extends`), else `defaults`.  A step
# the template fixes (`extends_fixed`) stops on another value; the file
# list form names every step, the fixed one too (Q2 of PLAN-5B).
.extends_of <- function(output) {
  ts <- .tpl_spec_of(output)
  t <- if (!is.null(ts)) tryCatch(.tpl_get(ts$name, "extends"), error = function(e) NULL)
  set <- .extends_norm(t$extends)
  out <- .extends_norm(output$extends, set)
  # (a plain [defaults], as files saved before 5b wrote it, on a template
  # that fixes a step reads as not written: its template's)
  own <- output$extends
  if (length(t$extends_fixed) && !is.null(own) && is.null(names(own)) &&
      identical(as.character(unlist(own)), "defaults")) out <- set
  for (s in t$extends_fixed) {
    if (identical(out[[s]], set[[s]])) next
    .ard_stop(sprintf(paste0("%s: template %s fixes extends' %s step to %s; write the other steps ",
                             "as a map ({data: none})."),
                      output$id, t$name, s, .extends_text(.extends_compact(list(set[[s]])))))
  }
  out
}

.extends_step <- function(output, step) .extends_of(output)[[step]]

#' What a report extends
#'
#' What a report extends, step by step: the files laid under it -- the
#' study's `defaults` -- in each of the
#' steps a report is made in (`data`, `analysis`, `content`), nearest
#' first.  The report's `extends:` says it, as a list of files for every
#' step, `none`, or a map by step (`{content: none}`).  A step the map does
#' not name, or a template report that writes none, takes its template's
#' (a template's set holds its `extends`, [tfl_template()]), else
#' `defaults`.  A report's style set is laid over these files in any case.
#' The page step has no files: its page is the report's page configuration
#' (`style:`, [tfl_styles()]), and an `extends` that names `page` stops.
#'
#' @param output A `tfl_output` ([tfl_read_output()]).
#' @param step One step's name; `NULL` for all.
#' @return The files laid under `step`, nearest first (`character(0)`:
#'   none); `NULL` `step`: a list by step (`data`, `analysis`, `content`).
#' @examples
#' o <- tfl_output("T-1", "table", extends = list(content = "none"))
#' tfl_output_extends(o)
#' tfl_output_extends(o, "data")
#' @export
tfl_output_extends <- function(output, step = NULL) {
  if (!inherits(output, "tfl_output")) .ard_stop("tfl_output_extends(): `output` is a tfl_output.")
  ext <- .extends_of(output)
  steps <- setdiff(.extends_steps, "page")
  if (is.null(step)) return(ext[steps])
  if (!is.character(step) || length(step) != 1L || !step %in% steps) {
    .ard_stop(sprintf("tfl_output_extends(): `step` is one of %s.", paste(steps, collapse = ", ")))
  }
  ext[[step]]
}

.layer_of <- function(nm, study) {
  if (identical(nm, "defaults")) return(study$defaults)
  if (startsWith(nm, "patterns/")) .old_form_stop("extends_pattern", "`extends`", was = sQuote(nm, FALSE))
  stop("`extends` names \"defaults\" or \"none\", not ", sQuote(nm), ".", call. = FALSE)
}

# `over` on top of `base`, part by part
.layer_over <- function(base, over) {
  list(data = .merge_map(base$data, over$data),
       codelists = .merge_map(base$codelists, over$codelists),
       content = .merge_content(base$content, over$content),
       # (an old page.rtf_default_format is its own layer's rtf_style shared
       # level, before the layers meet: a near layer's old key beats a far
       # layer's new one)
       page = .merge_map(.page_style_norm(base$page), .page_style_norm(over$page)))
}

# a map over a map: by key; an !unset removes the key; a `~` (NULL) key is
# not written, the base's stays (PRINCIPLES 11-24, L463); two maps recurse;
# a sequence (unnamed list or vector) replaces whole
.merge_map <- function(base, over) {
  if (is.null(over) || !length(over)) return(.drop_unset(base))
  if (is.null(base) || !length(base) || !.is_map(base) || !.is_map(over)) return(.drop_unset(over))
  for (k in names(over)) {
    v <- over[[k]]
    if (is.null(v)) next
    if (inherits(v, "tfl_unset")) {
      base[[k]] <- NULL
    } else if (.is_map(v) && .is_map(base[[k]])) {
      base[[k]] <- .merge_map(base[[k]], v)
    } else {
      base[[k]] <- v
    }
  }
  base
}

.is_map <- function(x) {
  is.list(x) && !inherits(x, c("tfl_call", "tfl_item", "tfl_r", "tfl_unset")) &&
    length(x) > 0L && !is.null(names(x)) && all(nzchar(names(x)))
}

# an !unset with nothing under it: gone (a report may unset a key no layer set)
.drop_unset <- function(x) {
  # (a call's own arguments too: rtf_border(top = !unset), listing_col(width = !unset))
  if (inherits(x, "tfl_call")) {
    if (length(x$args)) x$args <- .drop_unset(x$args)
    return(x)
  }
  # (an object -- an rtf_border, a tfl_r -- is a value; `[` would drop its class)
  if (!is.list(x) || is.object(x) || !length(x)) return(x)
  keep <- !vapply(x, inherits, NA, "tfl_unset")
  x <- x[keep]
  if (length(x)) x[] <- lapply(x, .drop_unset)
  x
}

# A card's arguments with every `~` (YAML null, an R NULL) left out, in the
# maps inside them and a call's arguments too: `~` is "not written" -- the
# layer below or the function's default applies, as when the argument is
# left out (PRINCIPLES 11-24, L463).  The one place: tfl_item() makes every
# card through it, so each path (the code, the merges, the cards) sees an
# argument it does not have.  `!unset` leaves the argument out of the call
# whatever is below; `!r NULL` passes NULL.  A sequence keeps its elements.
.drop_null <- function(x) {
  if (inherits(x, "tfl_call")) {
    if (length(x$args)) x$args <- .drop_null(x$args)
    return(x)
  }
  if (!is.list(x) || is.object(x) || !length(x)) return(x)
  nm <- names(x)
  if (!is.null(nm)) {
    x <- x[!(nzchar(nm) & vapply(x, is.null, NA))]
    if (!length(x)) return(x)
  }
  x[] <- lapply(x, .drop_null)
  x
}

# The content, a layer over the layers below (S1's finding on the sample's
# 12 tables, 2026-10-14; widened to every plan verb 2026-11-09).  An
# appended card overrides only what it writes.  By the verb's merge kind
# (.merge_kind()):
# * "dots": a verb whose `...` is named (plan_cells, plan_labels,
#   plan_levels, plan_digits, plan_nest, plan_stat_groups, plan_compare: the
#   schema's dots style "named") merges by key -- the report's keys win, the
#   layers' others stay, in the layers' order first;
# * "stack": a verb that stacks several items (.stack_verbs: plan_cell_style,
#   plan_filter, plan_hide, plan_after, plan_append): the layers' items stay
#   where they are and the report's go right after the last of them, as
#   rtfreporter accumulates them;
# * "arg": any other plan verb (one item per table), when the layers below
#   have one item of it: the report's items are folded onto that one in
#   order, argument by argument (.merge_by_arg) -- the report's win, one it
#   leaves out stays (a template's page_by, decimal, where survive a
#   report's max_rows, widths, a style key; titles are replaced whole, as a
#   positional argument is one argument).  rtfreporter merges two calls of
#   these the same way, last wins per argument.  `!unset` takes the
#   layers' argument away; a `~` is no argument (.drop_null()).  With
#   several items below, the report's replace them;
# * "whole": anything else (a figure's ggplot calls, table_plan ...): the
#   report's items replace every item of that verb below, in the place the
#   first of them had;
# * a verb only the report has goes where the generators' order puts it
#   (the schema's `rank`), else last.
.merge_content <- function(base, over) {
  .drop_unset_items(.merge_content_layers(base, over))
}

# an !unset argument with nothing under it means "leave the argument out", on
# every item that leaves the merge (the early returns, a verb only the report
# has, a "whole" or "stack" item: not only where the "arg" merge ran)
.drop_unset_items <- function(content) {
  if (inherits(content, "tfl_r") || !is.list(content)) return(content)
  lapply(content, function(it) {
    if (is.list(it) && is.list(it$args) && length(it$args)) it$args <- .drop_unset(it$args)
    it
  })
}

.merge_content_layers <- function(base, over) {
  # the content as R code (one !r): the later one wins whole
  if (inherits(over, "tfl_r")) return(over)
  if (inherits(base, "tfl_r")) return(if (length(over)) .table_plan_first(over) else base)
  if (!length(over)) return(.table_plan_first(base))
  if (!length(base)) return(.table_plan_first(over))
  fns_over <- unique(vapply(over, `[[`, "", "fn"))
  n_base <- table(vapply(base, `[[`, "", "fn"))
  out <- list()
  placed <- character()
  seen <- list()
  used <- list()
  for (it in base) {
    if (!it$fn %in% fns_over) {
      out <- c(out, list(it))
      next
    }
    own <- Filter(function(o) identical(o$fn, it$fn), over)
    kind <- .merge_kind(it$fn)
    if (kind == "stack") {
      # the layers' items stay; the report's follow the last of them.  A
      # report's item that is the layers' one again (the same arguments; a
      # plan_append part of the same name) updates it by argument instead of
      # adding a second (a saved report that repeats its template's part)
      hit <- .stack_same(it, own, used[[it$fn]])
      if (length(hit)) {
        upd <- own[[hit]]
        upd$args <- .merge_by_arg(it$args, own[[hit]]$args)
        out <- c(out, list(upd))
        used[[it$fn]] <- c(used[[it$fn]], hit)
      } else {
        out <- c(out, list(it))
      }
      seen[[it$fn]] <- (seen[[it$fn]] %||% 0L) + 1L
      if (seen[[it$fn]] == n_base[[it$fn]]) {
        out <- c(out, own[setdiff(seq_along(own), used[[it$fn]])])
        placed <- c(placed, it$fn)
      }
    } else if (!it$fn %in% placed) {
      if (kind == "dots" && length(own) == 1L) {
        merged <- own[[1L]]
        merged$args <- .merge_dots(it$args, own[[1L]]$args)
        out <- c(out, list(merged))
      } else if (kind == "arg" && n_base[[it$fn]] == 1L) {
        merged <- own[[1L]]
        merged$args <- it$args
        for (o in own) {
          merged$args <- .merge_by_arg(.drop_alternatives(it$fn, merged$args, o$args), o$args)
        }
        out <- c(out, list(merged))
      } else {
        out <- c(out, own)
      }
      placed <- c(placed, it$fn)
    }
  }
  rest <- Filter(function(o) !o$fn %in% placed, over)
  for (o in rest) out <- .insert_by_rank(out, o)
  .table_plan_first(out)
}

# the report's item of a stacking verb that is the layers' `it` again: a
# plan_append part of the same `name`, or any other item with the same
# arguments; its index in `own` (not one already `used`), else none
.stack_same <- function(it, own, used = integer()) {
  for (i in setdiff(seq_along(own), used)) {
    o <- own[[i]]
    if (identical(it$args, o$args)) return(i)
    if (identical(it$fn, "plan_append") && !is.null(it$args$name) &&
        identical(it$args$name, o$args$name)) return(i)
  }
  integer()
}

# the plan verbs that stack several items: an appended card adds to them
.stack_verbs <- c("plan_cell_style", "plan_filter", "plan_hide", "plan_after", "plan_append")

# how a report's item of `fn` meets the layers' (see .merge_content):
# "dots" (by key), "stack" (added after), "arg" (argument by argument), or
# "whole" (replaced; not a plan verb)
.merge_kind <- function(fn) {
  if (!startsWith(fn, "plan_")) return("whole")
  if (.dots_named(fn)) return("dots")
  if (fn %in% .stack_verbs) return("stack")
  "arg"
}

# arguments that cannot be given together (rtfreporter stops on both): the
# header of plan_col_header is `header` or `lines`.  When the over writes one
# of a group, the base's others go.
.arg_alternatives <- list(plan_col_header = list(c("header", "lines")))

.drop_alternatives <- function(fn, base, over) {
  for (grp in .arg_alternatives[[fn]]) {
    wrote <- intersect(grp, names(over))
    if (length(wrote)) base[setdiff(grp, wrote)] <- NULL
  }
  base
}

# the base's arguments updated by the over's, by name: the over's value
# replaces the base's whole; an argument over leaves out stays, and one it
# writes `~` (NULL: not written, L463); !unset takes it away.  When both
# values are maps (a named list, all names set: widths = list(...), a
# style's keys), they merge by key, one level:
# the over's key wins, an !unset key goes, a NULL key leaves the base's
.merge_by_arg <- function(base, over) {
  base <- base %||% list()
  for (k in names(over)) {
    if (!nzchar(k)) next
    v <- over[[k]]
    if (is.null(v)) next
    if (inherits(v, "tfl_unset")) {
      base[[k]] <- NULL
    } else if (.is_map(v) && .is_map(base[[k]])) {
      b <- base[[k]]
      for (kk in names(v)) {
        vv <- v[[kk]]
        if (is.null(vv)) next
        b[[kk]] <- if (inherits(vv, "tfl_unset")) NULL else vv
      }
      base[[k]] <- b
    } else {
      base[[k]] <- v
    }
  }
  base
}

# does the item of `fn` in `items` keep its arguments' origin one by one?  A
# named-dots verb always; any other single-item plan verb when it is the
# only one of its kind (then it is the merged item, or the one that replaced
# the others)
.arg_keyed <- function(fn, items) {
  kind <- .merge_kind(fn)
  kind == "dots" || (kind == "arg" &&
    sum(vapply(items, function(x) identical(x$fn, fn), NA)) == 1L)
}

# a verb whose `...` is a map by name (the schema says); FALSE without a schema
.dots_named <- function(fn) {
  sc <- tryCatch(tfl_schema(fn), error = function(e) NULL)
  identical(sc$dots$style %||% "", "named")
}

# the generators' order of a verb (the schema's `rank`); NA without one
.verb_rank <- function(fn) {
  sc <- tryCatch(tfl_schema(fn), error = function(e) NULL)
  r <- sc$rank
  if (is.null(r) || !length(r)) NA_real_ else as.numeric(r[1L])
}

# an item put after the last item whose rank is not above its own; last
# when ranks are not known
.insert_by_rank <- function(items, it) {
  r <- .verb_rank(it$fn)
  if (is.na(r) || !length(items)) return(c(items, list(it)))
  ranks <- vapply(items, function(x) .verb_rank(x$fn), 1)
  # after the last of a rank at or below its own; with none, before the
  # first ranked above it -- after the items of no rank before that (a
  # figure designer's layers have none: an item goes after them)
  below <- which(!is.na(ranks) & ranks <= r)
  above <- which(!is.na(ranks) & ranks > r)
  at <- if (length(below)) max(below) else if (length(above)) min(above) - 1L else length(items)
  append(items, list(it), after = at)
}

# table_plan is the table itself, not a layer: first, wherever a file put it
.table_plan_first <- function(items) {
  is_tp <- vapply(items, function(it) identical(it$fn, "table_plan"), NA)
  c(items[is_tp], items[!is_tp])
}

# -- the spec's version --------------------------------------------------------

# The version of the YAML spec's form (study.yml's `spec_version`): this
# reader's.  A study of a newer form is refused (update tflspec); one of
# an older form, or with none, stops with the list of the old forms and
# what to write instead (.old_form_lines(); canon 11-10 :377).  2: the old
# forms of R/spec_old_forms.R stop.
.spec_version <- 2L

# the packages a spec is written with: their versions, stamped into
# study.yml by whatever writes it (the app, the converter, the AI kit)
.spec_packages <- function() {
  pk <- c("tflspec", "rtfreporter", "cards", "cardx", "ggplot2")
  out <- list()
  for (p in pk) {
    v <- tryCatch(as.character(utils::packageVersion(p)), error = function(e) NULL)
    if (!is.null(v)) out[[p]] <- v
  }
  out
}

# study.yml's `spec_version` (`v`; `file` the study.yml): none or an older
# one stops with every old form (an old study is changed by hand, by the
# list), a newer one asks for a newer tflspec
.check_spec_version <- function(v, file) {
  n <- if (is.null(v)) 0L else suppressWarnings(as.integer(v[1L]))
  if (is.na(n)) stop("tfl_read_study_spec(): ", file, " has a spec_version that is not a number.", call. = FALSE)
  if (n < .spec_version) {
    f <- .old_forms()
    .old_form_stop("spec_version", file,
                   was = if (is.null(v)) "a study.yml with no `spec_version`" else
                     sprintf("a study.yml of spec_version %d", n),
                   instead = paste0(f$instead[f$id == "spec_version"], ":\n",
                                    paste(.old_form_lines(), collapse = "\n")))
  }
  if (n > .spec_version) {
    stop("tfl_read_study_spec(): ", file, " is of spec_version ", n, "; this tflspec reads up to ",
         .spec_version, ". Update tflspec.", call. = FALSE)
  }
  invisible()
}

# A named-dots verb's arguments over the layers' (plan_cells ...): by key,
# as .merge_map(); and a key that is one template in one layer and rows by
# name in the other (`default: "{n} ({p}%)"` in the defaults, `default:
# {n: ..., orr_ci: ...}` in the report) is both -- the template first, the
# rows after (what the sheets' default row and a report's rows make)
.merge_dots <- function(base, over) {
  tpl <- function(v) is.character(v) && length(v) == 1L && !inherits(v, c("tfl_r", "tfl_unset"))
  rows <- function(v) .is_map(v)
  for (k in intersect(names(base), names(over))) {
    b <- base[[k]]
    o <- over[[k]]
    if (tpl(b) && rows(o)) {
      over[[k]] <- c(list(b), o)
    } else if (rows(b) && tpl(o)) {
      over[[k]] <- c(list(o), b)
    }
  }
  .merge_map(base, over)
}

# page: rtf_tables's font_size_half_points (written by a converter before
# 0.0.24.9124): a table's font size is its plan's -- moved to the content's
# plan_style(font_size_half_points = ), the report's own plan_style key
# winning.  rtfreporter 0.9.0 has no rtf_tables(font_size_half_points = ),
# so it leaves the page either way: a content that is R code says its own
# (tfl_schema_check() names where)
.page_font_to_plan <- function(output) {
  fs <- output$page$rtf_tables$font_size_half_points
  if (is.null(fs)) return(output)
  output$page$rtf_tables$font_size_half_points <- NULL
  if (!length(output$page$rtf_tables)) output$page$rtf_tables <- NULL
  if (inherits(output$content, "tfl_r") || !output$kind %in% c("table", "listing")) {
    return(output)
  }
  k <- which(vapply(output$content, function(it) identical(it$fn, "plan_style"), NA))
  if (length(k)) {
    a <- output$content[[k[1L]]]$args
    if (is.null(a$font_size_half_points)) a$font_size_half_points <- fs
    output$content[[k[1L]]]$args <- a
  } else {
    output$content <- .insert_by_rank(output$content,
                                      tfl_item("plan_style", list(font_size_half_points = fs), from = "own"))
  }
  output
}

#' Write one part of a study's YAML spec
#'
#' Writes the study-level file of one part of a [tfl_read_study_spec()]
#' result -- what a builder changes for the whole study (the rounding every
#' report is forced to, `study$force`; a page configuration) -- in the form
#' the reader reads.  For
#' `"defaults"` the file is written by step (`force:`, the page sets
#' `styles:`, each complete, then `data:` and `content:`, each the step's
#' `defaults:` and its sets' parts, `styles:`, and `page:`, the study's
#' page, `defaults:`); written over the study's own `spec/defaults.yml`,
#' the whole study's blocks it does not write (`codelists:`, `adam_meta:`,
#' `figure_style:`, `options:`, `ard_statistics:`) are kept as the file has
#' them, before the page sets and the steps.
#'
#' @param study A `tfl_study_spec`.
#' @param part `"defaults"`, `"data"` or `"toc"`.  (`"patterns"` stops: a
#'   pattern file is an old form, its page a page set in `"defaults"`'
#'   `styles:`.)
#' @param path The file; `NULL`: the study's own (`spec/defaults.yml` ...).
#' @param name Removed with `part = "patterns"`; a value stops.
#' @return `path`, invisibly.
#' @examples
#' d <- system.file("extdata", "spec-yaml", package = "tflspec")
#' s <- tfl_read_study_spec(d)
#' f <- tempfile(fileext = ".yml")
#' tfl_write_study_part(s, "defaults", f)
#' identical(tfl_read_study_spec(d)$defaults$content[[1]]$fn,
#'           yaml::read_yaml(f)$content$defaults[[1]] |> names())
#' @export
tfl_write_study_part <- function(study, part = c("defaults", "data", "toc"),
                                 path = NULL, name = NULL) {
  fn <- "tfl_write_study_part()"
  if (!inherits(study, "tfl_study_spec")) .ard_stop(sprintf("%s: `study` is a tfl_study_spec.", fn))
  if (identical(part, "patterns") || !is.null(name)) {
    .old_form_stop("patterns_dir", fn, was = "a pattern file (`part = \"patterns\"`, `name`)")
  }
  part <- match.arg(part)
  keep_force <- FALSE
  y <- switch(part,
    defaults = {
      # (the study's force first: the rounding, canon 1.33; then a block a
      # step, canon 11-28 CANON-1)
      y <- c(if (length(study$force$content)) list(force = .force_out(study$force)),
             .defaults_steps_out(study))
      # (a block the read stopped at, tflspec_spec_keys' spec -- the force,
      # a step's block of an old form ...: the file's own block is kept,
      # not dropped)
      keep_own <- c(attr(study, "defaults_stopped"),
                    if (isTRUE(attr(study$force, "stopped"))) "force")
      y
    },
    data = .calls_out(study$data),
    toc = study$toc)
  if (is.null(path)) path <- file.path(.spec_dir(study$dir), paste0(part, ".yml"))
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  txt <- yaml::as.yaml(y, indent.mapping.sequence = TRUE, handlers = .yaml_out_handlers())
  # (written over the study's own defaults.yml: its whole-study blocks the
  # writer does not write -- codelists:, adam_meta:, figure_style:,
  # options:, ard_statistics: -- kept)
  own <- if (identical(part, "defaults") && !is.null(study$dir)) file.path(.spec_dir(study$dir), "defaults.yml")
  if (!is.null(own) && file.exists(path) && file.exists(own) &&
      identical(normalizePath(path, "/"), normalizePath(own, "/"))) {
    old <- readLines(path, encoding = "UTF-8", warn = FALSE)
    txt <- paste0(paste(.defaults_keep_blocks(strsplit(txt, "\n", fixed = TRUE)[[1L]], old,
                                              keep = keep_own),
                        collapse = "\n"), "\n")
  }
  writeLines(txt, path, useBytes = TRUE)
  invisible(path)
}

# spec/defaults.yml's page sets and step blocks of `study` as the file
# has them (canon 11-28 CANON-1; 11-29, the page sets): `styles:`, the study's page
# sets, each complete (`<name>: {page: ...}`; a set of no page, `{}`, and
# so is a name that has nothing in any step, so that it holds); then, for
# each step that has any, `<step>: {defaults:, styles:}` -- the step's
# study default and, the data and content steps, each set's part of that
# step; the page step's `defaults:` only, the study's page
.defaults_steps_out <- function(study) {
  part_out <- function(x, step) {
    if (identical(step, "content")) {
      if (inherits(x, "tfl_r")) x else .items_to_list(x)
    } else .calls_out(x)
  }
  empty_map <- stats::setNames(list(), character())
  sets <- study$styles %||% list()
  steps <- c("data", "content")
  bare <- vapply(sets, function(st) !any(vapply(steps, function(s) length(st[[s]]) > 0L, NA)), NA)
  pages <- names(sets)[!vapply(sets, function(st) is.null(st$page), NA) | bare]
  out <- list()
  if (length(pages)) {
    out$styles <- lapply(sets[pages], function(st) {
      # (no page set: the name alone, `{}`; a page set with nothing in it,
      # `{page: {}}`)
      if (is.null(st$page)) empty_map else list(page = if (length(st$page)) .calls_out(st$page) else empty_map)
    })
  }
  for (s in .defaults_steps) {
    b <- list()
    d <- study$defaults[[s]]
    if (length(d)) b$defaults <- part_out(d, s)
    if (s %in% steps) {
      has <- vapply(sets, function(st) length(st[[s]]) > 0L, NA)
      if (any(has)) b$styles <- lapply(sets[has], function(st) part_out(st[[s]], s))
    }
    if (length(b)) out[[s]] <- b
  }
  out
}

# `lines` (the writer's defaults.yml) with the blocks of `old` (the file
# it writes over) that `lines` has not, as `old` has them: the key's line
# to the next top-level key, the comment lines just above the key
# included.  Every top-level block the writer does not write is kept --
# the whole study's keys (codelists, adam_meta, figure_style, options,
# ard_statistics) and any key the reader stopped on (an old form, a key
# it does not take): never dropped.  The writer's own keys (force, styles,
# data, content, page) are its: one it did not write is gone (the study
# has none now), unless `keep` names it (the read stopped on it, so the
# study read has nothing of it to write).  The kept blocks keep their
# order and go before the page sets and the step blocks (styles, data,
# content, page), the whole study's things first (canon 11-28 CANON-1);
# at the end when the writer wrote none of those.
.defaults_keep_blocks <- function(lines, old, keep = NULL) {
  is_key <- function(x) grepl("^[A-Za-z_][A-Za-z0-9_.-]*:", x)
  key_of <- function(x) sub(":.*$", "", x)
  top <- is_key(old)
  keys <- ifelse(top, key_of(old), NA_character_)
  own <- setdiff(c("styles", .defaults_steps, "force"), keep)
  wrote <- key_of(lines[is_key(lines)])
  kept <- character()
  for (i in which(top)) {
    if (keys[i] %in% c(own, wrote) || keys[i] %in% keys[which(top)[which(top) < i]]) next
    nxt <- which(top & seq_along(old) > i)
    j <- if (length(nxt)) nxt[1L] - 1L else length(old)
    while (j > i && grepl("^#", old[j])) j <- j - 1L
    from <- i
    while (from > 1L && grepl("^#", old[from - 1L])) from <- from - 1L
    kept <- c(kept, old[from:j])
  }
  at <- which(is_key(lines) & key_of(lines) %in% c("styles", .defaults_steps))[1L]
  if (is.na(at)) c(lines, kept) else append(lines, kept, after = at - 1L)
}

# A table's normalize_ard() without `overall`, of a report whose hierarchy
# reads a set of records with its "any" row (over_variables = TRUE): the
# set's any_label (data.yml `records:`), else "Any <id>"
.any_label_default <- function(items, output, study) {
  if (inherits(items, "tfl_r") || !identical(output$kind, "table")) return(items)
  an <- Filter(function(e) !is.null(e$records) && grepl("hierarchical", e$method %||% "") &&
                 grepl("over_variables\\s*=\\s*TRUE", paste(as.character(e$args %||% ""), collapse = " ")),
               output$ard$analyses %||% list())
  if (!length(an)) return(items)
  rec <- .normalize_ard_sheet(.rows_df(lapply(study$data$records %||% list(), function(e) {
    m <- lapply(e, .sheet_cell); m$record_id <- m$id; m$id <- NULL; m
  }), .ard_spec_sheets$records), "records")
  lab <- .records_any_label(rec, an[[1L]]$records)
  if (is.null(lab)) return(items)
  lapply(items, function(it) {
    if (identical(it$fn, "normalize_ard") && is.null(it$args$overall) &&
        length(it$args$hierarchy)) it$args$overall <- lab
    it
  })
}

# A listing with no page size pages at the rows a page the retired `listing`
# template had (.listing_rows_a_page): a plan_listing and no plan_paginate_rows or
# plan_paginate_group among the resolved items (the report's, a template's or
# a style's say it; the study's defaults do not reach a listing) gets
# plan_paginate_rows(max_rows) last, from the "defaults".  Built and written
# in the program, not in the report's file; code (`tfl_r`) and a figure are
# left alone.
.listing_rows_a_page <- 22L
.listing_rows_default <- function(items, kind = NULL, provenance = FALSE) {
  if (inherits(items, "tfl_r") || identical(kind, "figure")) return(items)
  fns <- vapply(items, function(it) as.character(it$fn), "")
  if (!"plan_listing" %in% fns || any(c("plan_paginate_rows", "plan_paginate_group") %in% fns)) return(items)
  it <- tfl_item("plan_paginate_rows", list(max_rows = .listing_rows_a_page), from = "defaults")
  if (isTRUE(provenance)) {
    it$arg_from <- c(max_rows = "defaults")
    it$below <- NULL
  }
  c(items, list(it))
}

# The folder of a study's report files: spec/outputs, or -- while the AI's
# drafts are read and built (R/ai_adopt.R) -- the folder the option
# `tflspec.outputs_dir` names (relative to the study folder)
.outputs_dir <- function(dir) {
  o <- getOption("tflspec.outputs_dir")
  if (is.null(o)) return(file.path(.spec_dir(dir), "outputs"))
  if (grepl("^([A-Za-z]:)?[/\\]", o)) o else file.path(dir, o)
}

#' The named sets of a study
#'
#' A study's named sets: the names a report picks with `style:` -- the
#' built-in ones tflspec ships (`tfl_standard`, `tfl_small` and
#' `stf_t02`), its copied series' (`spec/series/<series>/series.yml`
#' `styles:`) and the study's own (`spec/defaults.yml`'s `styles:`, and
#' the names of the sets of its `data: styles:` and `content: styles:`).
#' A name's page set is complete: the report's whole page for the page
#' step -- the settings (`rtf_page`, `rtf_style`, `rtf_document`,
#' `rtf_tables`, `rtf_figures`, `rtf_titles`, `rtf_footnotes`,
#' `rtf_header`, `rtf_footer`) and the fixed lines of the header, footer,
#' titles and footnotes in the blocks `first` and `last` --, found in the
#' study's own sets, then its series', then the built-in ones; the
#' study's `page: defaults:` (what it changes over every set) lies over
#' it.  The data and content steps' sets of that name are what differs
#' from the step's default (`plan_style`, `plan_paginate_rows` ... over
#' the study's content; a built-in set's own: `tfl_small`'s and
#' `stf_t02`'s table look).  A set's content reaches every kind its cards
#' fit: a table all of them, a listing its layout's (not the cards of a
#' table's statistics, rows and groups), a figure none of the plan cards.
#' A study's or a series' set may not take the name of a built-in one;
#' copy one and save it under your own name.  The study's default is the
#' set `settings.style` of `study.yml` names (`tfl_standard` when it names
#' none).
#'
#' @param study The study: a `tfl_study_spec` ([tfl_read_study_spec()]) or
#'   the path of the study's folder.
#' @return A data frame, one row a set: `name`; `source` (`"built-in"`,
#'   `"series"` or `"study"`: where its page set is); `default` (`TRUE`
#'   for the one a report without `style:` gets); `page_keys` (its page
#'   set's keys, as written: the study's page not over it),
#'   `content_verbs` and `data_keys` (what the set holds in the content
#'   and data steps), each comma joined, empty for none.
#' @examples
#' s <- tfl_read_study_spec(system.file("extdata", "spec-yaml", package = "tflspec"))
#' tfl_styles(s)
#' @export
tfl_styles <- function(study) {
  fn <- "tfl_styles()"
  if (is.character(study) && length(study) == 1L && !is.na(study)) {
    study <- tfl_read_study_spec(study)
  }
  if (!inherits(study, "tfl_study_spec")) {
    .ard_stop(sprintf("%s: `study` is a tfl_study_spec, or the path of a study's folder.", fn))
  }
  own <- setdiff(names(study$styles), .tpl_style_builtin_names)
  ser <- .series_style_sets(study)
  nm <- unique(c(.tpl_style_builtin_names, names(ser), own))
  # (each set as written: its page set, what it changes in the other steps)
  src <- character(length(nm))
  sets <- lapply(seq_along(nm), function(i) {
    n <- nm[[i]]
    st <- if (n %in% .tpl_style_builtin_names) .tpl_style_builtin_set(n) else
      study$styles[[n]] %||% list()
    src[[i]] <<- if (n %in% .tpl_style_builtin_names) "built-in" else
      if (is.null(st$page) && length(ser[[n]])) "series" else "study"
    if (is.null(st$page) && length(ser[[n]])) st$page <- ser[[n]][[1L]]
    st
  })
  dflt <- .style_default_name(study)
  data.frame(
    name = nm,
    source = src,
    default = nm == dflt,
    page_keys = vapply(sets, function(x) paste(names(x$page), collapse = ", "), ""),
    content_verbs = vapply(sets, function(x) {
      if (inherits(x$content, "tfl_r")) return("!r")
      paste(unique(vapply(x$content, function(it) it$fn, "")), collapse = ", ")
    }, ""),
    data_keys = vapply(sets, function(x) paste(names(x$data), collapse = ", "), ""),
    stringsAsFactors = FALSE)
}

# The code lists a resolved report keeps: its own, in its order (a layer
# gives none: the study's lists are study$codelists, named where used)
.codelists_read <- function(all, own, output) {
  all[intersect(names(own), names(all))]
}
