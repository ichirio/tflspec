# The study's files of the YAML spec, and the layering of a report over its
# defaults (design: _archive/spec-format-redesign-2026-10-14.md, 3.2-3.4).
#
#   study.yml                 the study: id, title ..., keys, setup
#   spec/data.yml             datasets, populations (the data catalog)
#   spec/defaults.yml         the whole study's things (codelists, options ...),
#                             then a block a step (data, content, page): what
#                             every report starts from (`defaults:`) and the
#                             named sets a report picks (`styles:`, `style:`)
#   spec/toc.yml              the reports in order
#   spec/outputs/**/*.yml     one report a file (or several, `outputs:`)
#   spec/series/<series>/     the study's copy of a series and of the templates
#                             its reports use (tflplanner::tfl_copy_templates())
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
#' `spec/options.yml` holds the two values of the whole study that are not a
#' look (review doc section 3): `rounding:` (`sas`, a half away from zero,
#' or `r`, a half to even), which every report of the study uses whatever a
#' layer, a template or the report says, and `tokens:`, the company's default
#' tokens (the lowest layer: a report's `tokens:` > study.yml `tokens:` >
#' options.yml `tokens:`).  A token a report's page says that none of them
#' gives takes the series' default: the `tokens:` of the `options.yml` of
#' the study's series copies (`spec/series/<series>/options.yml`; a name two
#' copies give with different values is the study's to give):
#'
#' ```yaml
#' rounding: sas
#' tokens:
#'   COMPANY: Sample Pharma
#' ```
#'
#' Every report and ARD program's setup sets the rounding
#' (`options(rtfreporter.rounding = , cards.round_type = )`); a report's
#' `plan_digits(rounding = )`, or its `!unset`, is an error
#' ([tfl_resolve_output()]).  The file's keys are
#' a closed list: `rounding` and `tokens` (`options:` is read from
#' `defaults.yml` until the style move).  A study with no file has no
#' rounding and no tokens.  `defaults.yml` `force:` is an old form and
#' stops, as does the other old place of the rounding, study.yml's `settings:
#' rounding`.
#'
#' `spec/defaults.yml` holds the study's code lists and its ADaM metadata,
#' two things kept apart:
#'
#' * `codelists:` the study's code lists for display, by name (`SEX: [{value:
#'   F, label: Female}, ...]`; the lists of value-level metadata too).  A
#'   report or a template refers to one by its name, in R (a content
#'   argument `!r study$codelists$SEX`, as a `tflspec_v1/t_summary`
#'   report's `value_labels` names `SEX`, `RACE`, `ETHNIC` and `AGEGR1`); a
#'   reference to a list the study has not got is left out when the report is
#'   resolved.  No list reaches a report through its template: a report's code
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
#' `spec/defaults.yml` holds only what the whole study has: `codelists:`,
#' `adam_meta:` and `figure_style:` (the study's ARD statistics are its copy
#' of the part file `ard_statistics.yml`, [tfl_read_ard_statistics()]).  The
#' study's page and content defaults are its copy of the series
#' (`spec/series/<series>/templates/`: the page in its page styles,
#' `page_standard.yml` and the others, the table's cards, each with an
#' `id:`, in `style_table.yml`), which every report reaches
#' through the template it
#' names (`template: <series>/<name>`, [tfl_resolve_output()]).  The old
#' places stop with the classed error below, each saying where it moved:
#' `defaults.yml`'s `styles:`, `data:`, `content:` and `page:` (the study's
#' page sets and its step defaults) and `ard_statistics:`, study.yml's
#' `settings: style`, and a `spec/patterns/` file.  The keys a file takes are
#' a closed list: a key the list has not stops too.
#'
#' @param dir The study folder (holds `study.yml` and `spec/`).
#' @param skip_bad `TRUE` to leave out a report file that cannot be read, with a
#'   warning naming it (`tfl_read_outputs()`); `FALSE` (default) to stop there.
#' @return `tfl_read_study_spec()`: a list of class `tfl_study_spec` --
#'   `study` (`study.yml`, its `tokens:` the study's tokens), `data`,
#'   `options`
#'   (`spec/options.yml`: `rounding`, `"sas"`, `"r"` or `NULL`, `tokens`,
#'   a named list, empty when the study has none, and `options`, rtfreporter's
#'   and tflspec's options that are not a look, by name, as a named list: the
#'   look options, the font and its size, are the series style's),
#'   `series_tokens` (the series' default tokens: its series copies'
#'   `options.yml` `tokens:`, a named list),
#'   `codelists` (the study's code lists by name, each a
#'   character vector of the codes in order, named by the code when the list
#'   has labels: `c(F = "Female", M = "Male")`), `adam_meta` (a
#'   `tfl_define`, its tables empty when `defaults.yml` has no `adam_meta:`),
#'   `figure_style`
#'   (`defaults.yml`'s `figure_style:`: the study's figure style standard,
#'   tflspec's built-in one for a part it does not give),
#'   `toc`, `dir`.  A `spec/patterns/` file stops the read (an old form:
#'   a page is a page set, `styles: <name>: page:`).
#'   `tfl_read_outputs()`: a named list of `tfl_output`, by id.
#'
#'   The keys a file takes are a closed list (spec-keys-v2): a key of
#'   `study.yml` (its top level, `settings:`, `ai:`, `keys:`), a report file
#'   or `defaults.yml` (its top level, a step's block, `options:`) or
#'   `options.yml` (`rounding`, `tokens`)
#'   that the list does not have stops the
#'   read, every such key of the read in one error of class
#'   `tflspec_spec_keys` (fields `file`, `keys`, `problems`: a row a key,
#'   with what to write instead; for `tfl_read_study_spec()` also `spec`,
#'   the study read with those keys left out).  [tfl_check_spec()] gives
#'   them as rows.
#' @examples
#' d <- system.file("extdata", "spec-yaml", package = "tflspec")
#' s <- tfl_read_study_spec(d)
#' names(s)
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
  study <- rd(.study_path("study", dir))
  if (!is.null(study$tokens) && !.is_map(study$tokens)) {
    stop("tfl_read_study_spec(): study.yml: tokens: is a map ({NAME: text}).", call. = FALSE)
  }
  # (a folder with no study.yml reads as the current form)
  # (what the spec holds: study.yml without the keys it does not take)
  if (!is.null(study)) {
    study <- .study_yml_form_check(study, normalizePath(dir, "/", mustWork = FALSE),
                                   .study_path("study", dir))
  }
  # (a pattern file is an old form: canon 11-12 :380, :433)
  pat_files <- list.files(file.path(spec, "patterns"), "\\.ya?ml$")
  if (length(pat_files)) {
    .old_form_stop("patterns_dir", "tfl_read_study_spec(): spec/patterns/",
                   was = sprintf("%s (a pattern file)", paste(pat_files, collapse = ", ")))
  }
  dflt <- rd(file.path(spec, .study_file("defaults")))
  # (its keys a closed list, an old form among them: every one it does not
  # take raised, the rest read; R/spec_keys.R)
  p <- .defaults_yml_key_problems(dflt)
  .spec_keys_raise(p)
  dflt <- .defaults_yml_clean(dflt, p)
  if (file.exists(file.path(spec, "codelists.yml"))) {
    message("spec/codelists.yml is not read: a code list is the study's or a report's ",
            "(`codelists:` in spec/defaults.yml or the report's file).")
  }
  # a study defines reports, not templates (a report's own args and cards
  # say what differs); the templates its reports use are copied, whole, into
  # spec/series/<series>/ (tflplanner::tfl_copy_templates())
  if (dir.exists(.series_templates_dir(spec))) {
    stop("tfl_read_study_spec(): spec/templates/ is not read: a study defines reports, not ",
         "templates. A report that differs from a template changes its arguments or adds ",
         "cards after the template's; remove the folder. The templates a study uses are ",
         "copied into spec/series/<series>/ (tflplanner::tfl_copy_templates()).", call. = FALSE)
  }
  out <- structure(list(
    study = study,
    data = .calls_in(rd(file.path(spec, .study_file("data"))) %||% list()),
    # (the study's page and content defaults are its copy of the series,
    # spec/series/<series>/templates/standard*.yml: plan 23, P4)
    # the study's options (spec/options.yml: the rounding every report uses
    # and the company's tokens; R/spec_options.R)
    options = .options_yml_read(spec),
    # the series' default tokens: its series copies' options.yml `tokens:`,
    # for a token a report's page says that the study does not give (.tokens_resolve())
    series_tokens = .study_series_tokens(spec),
    # (its own lists, then the names only its series copies have: their
    # series.yml `codelists:`, R/series_codelists.R)
    codelists = .study_codelists_with_series(.study_codelists_read(dflt$codelists), spec),
    adam_meta = .adam_meta_read(dflt$adam_meta, .study_file("defaults")),
    # the figure style standard the study keeps (defaults.yml's figure_style:)
    figure_style = dflt$figure_style %||% list(),
    toc = rd(file.path(spec, .study_file("toc"))) %||% list(),
    dir = normalizePath(dir, "/", mustWork = FALSE)),
    class = "tfl_study_spec")
  out
}

# spec/ of a study folder, or the folder itself when it is a spec folder
# (the fixtures: defaults.yml beside outputs/)
.spec_dir <- function(dir) {
  sp <- file.path(dir, tfl_study_layout()[["spec"]])
  if (dir.exists(sp)) sp else dir
}

# a set's parts as a layer (a registry template's own style set,
# .tpl_own_style()): content items marked `from`, the
# rest (data, page) as plain lists with calls resolved.  A layer has no code
# lists (`codelists` is always empty): the study's are study$codelists, by
# name, and a report's are its own.
.layer_from_list <- function(y, from) {
  if (is.null(y)) y <- list()
  items <- if (inherits(y$content, "tfl_r")) y$content else {
    its <- lapply(y$content %||% list(), .item_from_list)
    lapply(its, function(it) { it$from <- from; it })
  }
  # (the study's rounding is options.yml's, not a layer's card: canon 11-10 :369)
  .layer_rounding_gone(items, from)
  list(data = .calls_in(y$data %||% list()), codelists = list(),
       content = items, page = .calls_in(y$page %||% list()))
}

#' @rdname tfl_read_study_spec
#' @export
tfl_read_outputs <- function(dir, skip_bad = FALSE) {
  # (in a pass over the study's reports, read once: R/outputs_once.R)
  .outputs_read_once(dir, skip_bad, function() .read_outputs_files(dir, skip_bad))
}

.read_outputs_files <- function(dir, skip_bad = FALSE) {
  out_dir <- .outputs_dir(dir)
  files <- list.files(out_dir, "\\.ya?ml$", recursive = TRUE, full.names = TRUE)
  read <- .read_output_kept(out_dir, files)
  outs <- list()
  where <- character()
  for (f in files) {
    # (`skip_bad`: a file that cannot be read is left out with a warning,
    # so that one report's broken file stops no other -- tfl_check_spec()
    # and the AI's check say which file it is)
    r <- if (isTRUE(skip_bad)) {
      tryCatch(read(f), error = function(e) {
        warning(sprintf("tfl_read_outputs(): %s is left out, it cannot be read: %s",
                        basename(f), conditionMessage(e)), call. = FALSE)
        NULL
      })
    } else read(f)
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

# tfl_read_output() for the report files `files` of the folder `out_dir`,
# each file's read kept across calls (tflspec#1392: each report's program
# read every report of the study again, N^2 reads on a cold path) under the
# file's stamp (path, size, modification time), the stamp of the rest of
# its study's spec folder (its copies of the series, which a report's read
# looks in) and the package's options: a file written again is read
# again.  A folder in no study with a spec folder of its own: read each
# time.
.read_output_kept <- function(out_dir, files) {
  sd <- .study_dir_of_file(file.path(out_dir, "x.yml"))
  rest <- if (!is.null(sd)) .spec_files_stamp(sd, outputs = FALSE)
  if (is.null(rest) || !length(files)) return(tfl_read_output)
  stamp <- stats::setNames(.files_stamp(files), files)
  opts <- .kept_state()
  function(f) {
    .keep_pure("read_output", list(stamp[[f]], rest, opts), function() tfl_read_output(f))
  }
}

# -- the report fold ---------------------------------------------------------

#' A report folded on its template's chain
#'
#' `tfl_resolve_output()` folds a report on its template's chain
#' (`template: {name: <series>/<template>}`; canon 12-01: a report uses one
#' template): the template's definitions root to leaf, then the report's own
#' blocks as the last definition ([tfl_template_resolve()]).  Data and
#' analysis rows merge by `id`; content cards merge by the chain's rules (a
#' creator card by argument, a card with an `id:` replaces the card of that
#' id, any other card is added), then one call per verb, in the verbs' order;
#' the page is the chain's pages folded (a style's under the layout's) under
#' the report's `page:`, a band printing its `first` lines, then the body lines
#' (the report's, by number), then its `last` lines.  The study's page and
#' content defaults are its copy of the series (`spec/series/<series>/`).  A
#' report on a template of the package's registry (`template: {name: demog}`)
#' folds on the style of the study's series its `style` names, else
#' its kind's page and look, the registry template's items between that style and the
#' report's own (each item's `from` says where it came from).  A report that
#' names no template stops.  A `plan_digits(rounding = )` in a report's content
#' (or an `!unset` of it) stops, whatever its value (class
#' `tflspec_rounding_arg`): the rounding is set once, in `spec/options.yml`
#' `rounding:`.
#'
#' @param output A `tfl_output` as read from its file.
#' @param study A `tfl_study_spec` (its folder: its copy of the series).
#' @param provenance `TRUE` to say where each content item's arguments come
#'   from, for a report on a registry template: each item gets `arg_from` (a
#'   named character vector, one an argument: `"own"`, `"defaults"`,
#'   `"style:<name>"` or `"template:<name>"`) and `below` (the same verb's
#'   item with the report's own left out, `NULL` when none has it).  `FALSE`
#'   (default): the items as they are.
#' @param tokens A named list of text (`list(OUTPUT_SECTION = "Demographics")`):
#'   tokens of the report's own layer, as its top-level `tokens:` (one name in
#'   both stops).
#' @return The `tfl_output`, resolved (attribute `resolved` = `TRUE`).  Its
#'   `$tokens` is the merged set: the report's `tokens:` and `tokens =`, then
#'   study.yml's `tokens:` and the `STUDY_*` fields, then options.yml's `tokens:`,
#'   the earlier winning, and for a token its page says that none of them
#'   gives, the series copies' options.yml `tokens:`; its `$page` carries no tokens.  Its attribute
#'   `"from"` holds `page`: for each page key, band, block and line, the
#'   definition that last set it, or `"report"` ([tfl_template_resolve()]).
#' @examples
#' d <- system.file("extdata", "spec-yaml", package = "tflspec")
#' s <- tfl_read_study_spec(d)
#' out <- tfl_resolve_output(tfl_read_outputs(d)[["T-14-1-1"]], s)
#' vapply(out$content, function(it) it$fn, "")
#' @export
tfl_resolve_output <- function(output, study, provenance = FALSE, tokens = NULL) {
  # (once a call: a maker asks for the same report again, R/call_once.R)
  if (.call_once_open()) on.exit(.call_once_close(), add = TRUE)
  .once("resolve", list(output, study, provenance, tokens, .call_once_options()),
        function() .resolve_output(output, study, provenance, tokens))
}

.resolve_output <- function(output, study, provenance, tokens) {
  # its template's series' functions (tflspec#1096): in scope while it is
  # resolved, and kept on the result for its code and checks
  # (.with_series_fns())
  fns <- .series_fns_for(output, .series_study_dir(study))
  out <- .with_series_fns_value(fns, .report_fold(output, study, provenance, tokens,
                                                  who = "tfl_resolve_output()"))
  if (!is.null(fns)) attr(out, "series_fns") <- fns
  .fig_cards_no_plot(out)
  out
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
  is_stub <- function(it) .card_has_role(it$fn, "stub")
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
  tpl <- Filter(function(it) .card_has_editor(it$fn, "header_lines") &&
                  startsWith(it$from %||% "", "template:"), below)
  th <- if (length(tpl)) tpl[[1L]]$args$header
  stub <- Filter(function(c) !all(as.character(unlist(c$cols)) == ".values"), th)
  if (!length(stub)) return(own)
  for (i in which(vapply(own, function(it) .card_has_editor(it$fn, "header_lines"), NA))) {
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
# (.merge_kind(): the schema's `merge:`, .card_merge(), SR0934):
# * "dots": an rtfreporter verb whose `...` is named (plan_cells,
#   plan_labels, plan_levels, plan_digits, plan_nest, plan_stat_groups,
#   plan_compare: the schema's dots style "named") merges by key -- the
#   report's keys win, the layers' others stay, in the layers' order first;
# * "stack": a verb that stacks several items (`merge: stack`:
#   plan_cell_style, plan_filter, plan_hide, plan_after, plan_append): the
#   layers' items stay where they are and the report's go right after the
#   last of them, as rtfreporter accumulates them;
# * "args": any other rtfreporter verb (one item per table), when the layers below
#   have one item of it: the report's items are folded onto that one in
#   order, argument by argument (.merge_by_arg) -- the report's win, one it
#   leaves out stays (a template's page_by, decimal, where survive a
#   report's max_rows, widths, a style key; titles are replaced whole, as a
#   positional argument is one argument).  rtfreporter merges two calls of
#   these the same way, last wins per argument.  `!unset` takes the
#   layers' argument away; a `~` is no argument (.drop_null()).  With
#   several items below, the report's replace them;
# * "whole": anything else (a figure's ggplot calls; table_plan,
#   normalize_ard and rtfplot say `merge: whole`): the
#   report's items replace every item of that verb below, in the place the
#   first of them had;
# * a verb only the report has goes where the generators' order puts it
#   (the schema's `rank`), else last.
.merge_content <- function(base, over) {
  .drop_unset_items(.merge_content_layers(base, over))
}

# an !unset argument with nothing under it means "leave the argument out", on
# every item that leaves the merge (the early returns, a verb only the report
# has, a "whole" or "stack" item: not only where the "args" merge ran)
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
  if (inherits(base, "tfl_r")) return(if (length(over)) .content_ends(over) else base)
  if (!length(over)) return(.content_ends(base))
  if (!length(base)) return(.content_ends(over))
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
      } else if (kind == "args" && n_base[[it$fn]] == 1L) {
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
  .content_ends(out)
}

# the report's item of a stacking verb that is the layers' `it` again: a
# plan_append part of the same `name`, or any other item with the same
# arguments; its index in `own` (not one already `used`), else none
.stack_same <- function(it, own, used = integer()) {
  for (i in setdiff(seq_along(own), used)) {
    o <- own[[i]]
    if (identical(it$args, o$args)) return(i)
    if (.card_has_role(it$fn, "append") && !is.null(it$args$name) &&
        identical(it$args$name, o$args$name)) return(i)
  }
  integer()
}

# how a report's item of `fn` meets the layers' (see .merge_content):
# "dots" (by key), "stack" (added after), "args" (argument by argument), or
# "whole" (replaced)
.merge_kind <- function(fn) .card_merge(fn)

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
  kind == "dots" || (kind == "args" &&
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

# table_plan is the table itself, not a layer: first, wherever a file put
# it; and a figure's image last (.fig_image_last())
.content_ends <- function(items) {
  items <- .fig_image_last(items)
  is_tp <- vapply(items, function(it) .card_is_head(it$fn, "table"), NA)
  c(items[is_tp], items[!is_tp])
}

# A figure's image (rtfplot, .fig_image_fn(): what lays the plot out) is its
# last item, wherever a file or a merge put it: a report's own item merged
# under its template's or style's content goes before it
.fig_image_last <- function(items) {
  if (inherits(items, "tfl_r") || !is.list(items) || !length(items)) return(items)
  is_img <- vapply(items, function(it) is.list(it) && identical(it$fn, .fig_image_fn()), NA)
  c(items[!is_img], items[is_img])
}

# -- the spec's version --------------------------------------------------------

# The version of the YAML spec's form (study.yml's `spec_version`): this
# reader's.  A study of a newer form is refused (update tflspec); one of
# an older form, or with none, stops with the list of the old forms and
# what to write instead (.old_form_lines(); canon 11-10 :377).  2: the old
# forms of R/spec_old_forms.R stop; 3: the first version of the new form
# (spec SR0012), an older one stops (SR0014).
.spec_version <- 3L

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

# The one rule for a `spec_version` (study.yml's, a part file's): its number
# (none is 0L) and whether it is "bad" (not one number), "old" (below
# .spec_version), "new" (above) or "ok".  The callers word the stops.
.spec_version_check <- function(v) {
  n <- if (is.null(v)) 0L else suppressWarnings(as.integer(v[1L]))
  state <- if (!is.null(v) && length(v) != 1L || is.na(n)) "bad" else
    if (n < .spec_version) "old" else if (n > .spec_version) "new" else "ok"
  list(n = n, state = state)
}

# study.yml's `spec_version` (`v`; `file` the study.yml): none or an older
# one stops with every old form (an old study is changed by hand, by the
# list), a newer one asks for a newer tflspec
.check_spec_version <- function(v, file) {
  chk <- .spec_version_check(v)
  n <- chk$n
  if (chk$state == "bad") stop("tfl_read_study_spec(): ", file, " has a spec_version that is not a number.", call. = FALSE)
  if (chk$state == "old") {
    f <- .old_forms()
    .old_form_stop("spec_version", file,
                   was = if (is.null(v)) "a study.yml with no `spec_version`" else
                     sprintf("a study.yml of spec_version %d", n),
                   instead = paste0(f$instead[f$id == "spec_version"], ":\n",
                                    paste(.old_form_lines(), collapse = "\n")))
  }
  if (chk$state == "new") {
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
  if (inherits(output$content, "tfl_r") || !output$kind %in% .kind_tabular()) {
    return(output)
  }
  k <- which(vapply(output$content, function(it) .card_has_role(it$fn, "style"), NA))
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
#' report uses, `study$options`) -- in the form the reader reads.
#' `"defaults"` stops: `spec/defaults.yml` holds the whole study's code
#' lists, ADaM metadata and figure style, which no builder
#' writes here, and the study's page and content defaults are its copy of
#' the series (`spec/series/<series>/templates/standard*.yml`).
#'
#' @param study A `tfl_study_spec`.
#' @param part `"data"`, `"toc"` or `"options"` (`spec/options.yml`: the
#'   rounding and the company's tokens).  (`"defaults"` and `"patterns"`
#'   stop.)
#' @param path The file; `NULL`: the study's own (`spec/defaults.yml` ...).
#' @param name Removed with `part = "patterns"`; a value stops.
#' @return `path`, invisibly.
#' @examples
#' d <- system.file("extdata", "spec-yaml", package = "tflspec")
#' s <- tfl_read_study_spec(d)
#' f <- tempfile(fileext = ".yml")
#' tfl_write_study_part(s, "toc", f)
#' @export
tfl_write_study_part <- function(study, part, path = NULL, name = NULL) {
  fn <- "tfl_write_study_part()"
  if (missing(part)) {
    stop(fn, ": `part` is required: \"data\", \"toc\" or \"options\".", call. = FALSE)
  }
  if (!inherits(study, "tfl_study_spec")) .ard_stop(sprintf("%s: `study` is a tfl_study_spec.", fn))
  if (identical(part, "patterns") || !is.null(name)) {
    .old_form_stop("patterns_dir", fn, was = "a pattern file (`part = \"patterns\"`, `name`)")
  }
  part <- match.arg(part, c("defaults", "data", "toc", "options"))
  if (identical(part, "defaults")) {
    .ard_stop(sprintf(paste0("%s: spec/defaults.yml holds the whole study's codelists, adam_meta ",
                             "and figure_style, which no builder writes here; the ",
                             "study's page and content defaults are its copy of the series ",
                             "(spec/series/<series>/templates/standard_*.yml)."), fn))
  }
  y <- switch(part,
    data = .calls_out(study$data),
    toc = study$toc,
    options = .options_out(study$options))
  if (is.null(path)) path <- file.path(.spec_dir(study$dir), paste0(part, ".yml"))
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  txt <- yaml::as.yaml(y, indent.mapping.sequence = TRUE, handlers = .yaml_out_handlers())
  writeLines(txt, path, useBytes = TRUE)
  invisible(path)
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
    if (.card_is_data_step(it$fn) && is.null(it$args$overall) &&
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
  if (!any(vapply(fns, .card_is_head, NA, kind = "listing")) ||
      any(vapply(fns, .card_has_role, NA, role = "row_pages"))) return(items)
  it <- tfl_item("plan_paginate_rows", list(max_rows = .listing_rows_a_page), from = "defaults")
  if (isTRUE(provenance)) {
    it$arg_from <- c(max_rows = "defaults")
    it$below <- NULL
  }
  c(items, list(it))
}

# The folder of a study's report files: spec/outputs, or -- while the AI's
# drafts are read and built (tflplanner's R/ai_adopt.R) -- the folder the option
# `tflspec.outputs_dir` names (relative to the study folder)
.outputs_dir <- function(dir) {
  o <- getOption("tflspec.outputs_dir")
  if (is.null(o)) return(file.path(.spec_dir(dir), .study_file("outputs")))
  if (grepl("^([A-Za-z]:)?[/\\]", o)) o else file.path(dir, o)
}

#' The style definitions of a study's series
#'
#' The styles a report may name in `template:` (`<series>/<name>`): the
#' style definitions of the study's copied series
#' (`spec/series/<series>/templates/<name>.yml`, else the installed
#' series'), such as `tflspec_v1`'s page styles `page_standard`,
#' `page_small` and its looks
#' `style_table`, `style_figure`.  A style is a definition of a style's keys only
#' (`name`, `label`, `extends`, `page`, `content`, `figure_style`).  A
#' study's extra style is a definition file added to its copy.
#'
#' @param study The study: a `tfl_study_spec` ([tfl_read_study_spec()]) or
#'   the path of the study's folder.
#' @param series The series; `NULL` (default): the study's one copied
#'   series (a study with none, or several, stops).
#' @return A data frame, one row a style: `name`; `series`; `extends` (the
#'   definition it extends, several comma joined, `NA` for none); `page_keys` (the keys of its
#'   folded page, comma joined, empty for none).
#' @examples
#' s <- tfl_read_study_spec(system.file("extdata", "spec-yaml", package = "tflspec"))
#' tfl_styles(s)
#' @export
tfl_styles <- function(study, series = NULL) {
  fn <- "tfl_styles()"
  if (is.character(study) && length(study) == 1L && !is.na(study)) {
    study <- tfl_read_study_spec(study)
  }
  if (!inherits(study, "tfl_study_spec")) {
    .ard_stop(sprintf("%s: `study` is a tfl_study_spec, or the path of a study's folder.", fn))
  }
  if (is.null(series)) {
    series <- .report_fold_series(study, fn = fn, name_with = "pass `series = ` (the series' name)")
  }
  if (!is.character(series) || length(series) != 1L || is.na(series) || !nzchar(series)) {
    .ard_stop(sprintf("%s: `series` is one series name.", fn))
  }
  nm <- .style_def_names(series, study$dir)
  ext <- vapply(nm, function(n) {
    sd <- if (!is.null(study$dir) &&
              file.exists(.series_template_file(file.path(.study_series_root(study$dir), series),
                                                 n))) study$dir
    e <- .tpl_extends_names(.tpl_def_read(.template_file(paste0(series, "/", n), sd),
                                          .series_handlers())$extends)
    if (is.character(e) && length(e)) paste(e, collapse = ", ") else NA_character_
  }, "", USE.NAMES = FALSE)
  data.frame(
    name = nm,
    series = rep(series, length(nm)),
    extends = ext,
    page_keys = vapply(nm, function(n) {
      paste(names(.style_def_page(n, series, study$dir)), collapse = ", ")
    }, "", USE.NAMES = FALSE),
    stringsAsFactors = FALSE)
}

# The code lists a resolved report keeps: its own, in its order (a layer
# gives none: the study's lists are study$codelists, named where used)
.codelists_read <- function(all, own, output) {
  all[intersect(names(own), names(all))]
}
