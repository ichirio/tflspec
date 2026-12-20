# ---- a report folded on its template's chain (PR-3b) -----------------------------
#
# The one resolve path (plan 23, P1): every report names a template and is
# folded on its chain by R/tpl_chain.R's rules, the report itself the last
# definition, named "report".  No study layer (spec/defaults.yml), no style
# set and no `extends:` of the report are read: the study's page and content
# defaults live in its copy of the series (P4).
#
#   the chain        .tpl_def(): the definitions root -> leaf, every one's
#                    `page:` folded too, styles and layouts alike (P1)
#   data, analysis   the report's rows over the template's by id
#                    (.rows_over(), P7); a data map is the report's own data
#                    when the template fills no analysis set from it
#   content          the report's cards over the chain's (.cards_over(..,
#                    "report"), P6); one call per verb (.plan_merge_repeats())
#                    and the cards in the verbs' order (.report_fold_rank(),
#                    P2), what every program writer gets
#   page             the report's `page:` over the chain's (.page_over());
#                    the bands' `first:` / `last:` blocks are the fixed lines
#                    of the chain, the numbered lines the body
#
# Where each page value came from (P13): `attr(, "from")$page`, a named
# character vector -- for each key the definition that last set it, or
# "report":
#
#   "<key>", "<key>.<arg>"            a setting (rtf_page, rtf_style ...) and
#                                     each argument it writes
#   "<band>"                          a band (header, footer, titles,
#                                     footnotes): the last to write any of it
#   "<band>.first", "<band>.last"     a block of fixed lines: the last to
#                                     write any of its lines
#   "<band>.first.<n>", "<band>.last.<n>"   one fixed line
#   "<band>.<n>"                      one body line
#
# A registry template's report (`template: {name: demog}`, no series) folds
# on the style of the study's series its `style` names, else
# its kind's page and look (Q-A; several series stop): that chain's cards are the
# one layer under the registry template's items, which keep their own
# machinery (the A use's call and the lines after it, the routes) until the
# registry templates are series definitions.

# The study's copied series when it has one (Q-A; a study may hold several, canon 12-04): its name.  A study read without its
# folder reads the package's own (tflspec_v1, as tfl_template_resolve()
# reads the series folders); none copied, or several, stop.
.report_fold_series <- function(study, id = NULL, fn = NULL,
                                name_with = "name the series (`<series>/<template>`)") {
  dir <- study$dir
  if (!is.character(dir) || length(dir) != 1L || is.na(dir)) return(.style_series_default)
  root <- .study_series_root(dir)
  s <- if (dir.exists(root)) basename(list.dirs(root, full.names = TRUE, recursive = FALSE)) else character()
  s <- s[file.exists(.series_spec_file(file.path(root, s)))]
  who <- if (!is.null(id)) paste0(id, ": ") else if (!is.null(fn)) paste0(fn, ": ") else ""
  if (!length(s)) {
    stop(sprintf(paste0("%sthe study copies no series (spec/series/<series>/): a report's template ",
                        "and its style are the study's copy of a series; copy one with ",
                        "tflplanner::tfl_copy_templates()."), who), call. = FALSE)
  }
  if (length(s) > 1L) {
    # (several series are on hold, canon 12-05: a report that names its series reads it; what
    # names none -- a registry template's report, a blank template, the study's setup -- stops)
    stop(sprintf(paste0("%sthe study copies several series (%s); %s: what names no series (a ",
                        "registry template's report, a blank template, the study's setup) takes its ",
                        "style only from a study with one series."),
                 who, paste(s, collapse = ", "), name_with), call. = FALSE)
  }
  s
}

# Is `name` ("<series>/<definition>") a style of its series, read in the
# study's copy when `study_dir` has one, else in the series folders?  A
# report that names one is written as its own items (a report SPEC report:
# the sheets, the AI kit's answers); one on a layout or a registry template
# is a template report.
# (every report asks it when read: for a study's copy of a series, the
# answer is kept with the time and size of the definition's files, its
# `extends:` chain, and given again while they are as they were.  A name
# that does not read, or read from the series folders -- found by the
# library paths and options -- is asked again)
.tpl_style_name_memo <- new.env(parent = emptyenv())
.tpl_is_style_name <- function(name, study_dir = NULL) {
  if (!.tpl_is_file_name(name)) return(FALSE)
  name <- .tpl_name_in(name)
  sd <- .report_fold_dir(list(dir = study_dir), sub("/.*$", "", name))
  key <- if (length(sd) == 1L && nzchar(sd)) paste(name, sd, sep = "\r")
  m <- if (!is.null(key)) .tpl_style_name_memo[[key]]
  if (!is.null(m) && identical(.tpl_files_stamp(m$files), m$stamp)) return(m$style)
  def <- tryCatch(.tpl_def(name, sd), error = function(e) NULL)
  if (is.null(def)) return(FALSE)
  style <- identical(attr(def, "style"), sub("^[^/]*/", "", name))
  files <- as.character(attr(def, "files"))
  if (!is.null(key) && length(files)) {
    assign(key, list(style = style, files = files, stamp = .tpl_files_stamp(files)),
           envir = .tpl_style_name_memo)
  }
  style
}

# Files' time and size, as one text (a file gone: NA)
.tpl_files_stamp <- function(files) {
  i <- file.info(files, extra_cols = FALSE)
  paste(format(as.numeric(i$mtime), digits = 15L), i$size, collapse = "|")
}

# The study a report file belongs to, read from where the file is: the
# nearest folder above it that holds the study's series (`<study>/spec/series`;
# a draft in `<study>/ai/spec/outputs` is in the study too).  NULL when no
# folder above it has one (a file out of any study).
.study_dir_of_file <- function(path) {
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path)) return(NULL)
  d <- normalizePath(dirname(path), winslash = "/", mustWork = FALSE)
  for (i in 1:8) {
    if (dir.exists(.study_series_root(d))) {
      return(if (identical(basename(d), "spec") && dir.exists(file.path(dirname(d), "spec"))) dirname(d) else d)
    }
    up <- dirname(d)
    if (identical(up, d)) break
    d <- up
  }
  NULL
}

# The series a report's template names (`<series>/<name>`): its name; NULL when
# the report names none (a registry template, a blank template)
.report_named_series <- function(output) {
  ts <- tryCatch(.tpl_spec_of(output), error = function(e) NULL)
  if (!is.null(ts) && .tpl_is_file_name(ts$name)) sub("/.*$", "", ts$name)
}

# The study folder a series template is read in: the study's, when it has
# copied that series; else none (the series folders)
.report_fold_dir <- function(study, series) {
  dir <- study$dir
  if (is.character(dir) && length(dir) == 1L && !is.na(dir) &&
      file.exists(.series_spec_file(file.path(.study_series_root(dir), series)))) dir
}

# A report resolved by the fold: the same shape tfl_resolve_output() gives
# (attribute `resolved`), and `attr(, "from")$page` (P13).  `provenance`:
# each content item's `arg_from` and `below`, for a registry template's
# report (its layers say them); a series template's items say `from`.
.report_fold <- function(output, study, provenance = FALSE, tokens = NULL, who = ".report_fold()") {
  if (!inherits(output, "tfl_output")) stop(who, ": `output` is a tfl_output.", call. = FALSE)
  if (!inherits(study, "tfl_study_spec")) stop(who, ": `study` is a tfl_study_spec.", call. = FALSE)
  # (a report the fold gave: as it is -- its chain is folded into it, and
  # its template's name is gone)
  if (isTRUE(attr(output, "resolved")) && is.null(output$template)) return(output)
  output <- .tokens_report_layer(output, tokens, who)
  output$codelists <- .codelists_refs(output$codelists, study$codelists, output$id, who)
  ts <- .tpl_spec_of(output)
  if (is.null(ts)) .report_no_template_stop(output, who)
  own_said <- output$content
  registry <- !.tpl_is_file_name(ts$name)
  # (content objects: the chain's cards go into each placed object of the
  # report's kind, as into a flat content; a registry template's report
  # does it itself)
  objects <- !registry && .content_cards(output$content, output$kind)
  inner <- output
  if (objects) inner$content <- list()
  out <- if (registry) .report_fold_registry(inner, study, provenance) else
    .report_fold_series_tpl(inner, study)
  from <- attr(out, "from")
  # (a series template's report: where each item comes from, and with
  # `provenance` each argument, as a registry template's report says them)
  if (!registry && !objects && (out$kind %||% "table") %in% .kind_tabular()) {
    out$content <- .series_provenance(out$content, output, study, ts$name, provenance)
  }
  if (objects) {
    chain <- if (inherits(out$content, "tfl_r")) list() else out$content %||% list()
    placed <- .placed_objects(output)
    out$content <- lapply(output$content, function(card) {
      if (!.content_is_object(card) || !card$fn %in% placed ||
          !identical(.card_kind(card, output$kind), output$kind %||% "table")) return(card)
      cl <- .cards_over(.items_to_list(chain), .items_to_list(card$items), "report")$cards
      card$items <- .plan_merge_repeats(lapply(cl, .item_from_list), output$id)
      card
    })
  }
  # (an `!unset` argument left after the fold had nothing under it: the
  # argument is left out, as the content merge does, .drop_unset_items())
  out$content <- .cards_apply(out$content, out$kind, .drop_unset_items)
  # (a table's making cards: normalize_ard() before table_plan(), its own
  # when no layer writes one -- canon 12-01, one per report, always first)
  out$content <- .cards_apply(out$content, out$kind,
                              .making_cards_first)
  # (a figure's image item last: the report's own layers go before it)
  out$content <- .cards_apply(out$content, out$kind, .fig_image_last)
  # (a table's or a listing's verbs by rank; a figure's layers stay in their
  # order, which draws them)
  if ((out$kind %||% "table") %in% .kind_tabular()) {
    out$content <- .cards_apply(out$content, out$kind, .report_fold_rank)
  }
  out$content <- .cards_apply(out$content, out$kind,
                              function(items) .any_label_default(items, out, study))
  # the study's code lists the content names (study$codelists$SEX): one the
  # study has not got is taken out (a template's default may name one); the
  # lists go with the report, for the package's runners.  The report's own
  # references are checked, not taken out in silence: tfl_check_spec().
  out$content <- .cards_apply(out$content, out$kind,
                              function(items) .study_refs_prune(items, study$codelists))
  attr(out, "study_codelists") <- study$codelists %||% list()
  out$content <- .cards_apply(out$content, out$kind,
                              function(items) .listing_rows_default(items, out$kind, provenance))
  # the study's rounding (options.yml): a table's own rounding takes the
  # study's, warned of when it differs
  out$content <- .rounding_over(out$content, study, out, own = own_said)
  attr(out, "study_rounding") <- .study_rounding(study)
  # the study's format sets (settings.format_sets): plan_digits()' set names
  # opened, the parameters' sets of settings.params (R/format_sets.R)
  out <- .fmtsets_output(out, study)
  out$page <- .report_fold_page(out$page)
  # the tokens: the report's (`tokens:`, `tokens =`), the study's, options.yml's
  out <- .tokens_resolve(out, study)
  out <- .page_font_to_plan(out)
  # (a variable a data row gives its levels takes no code list: the study's is
  # not put on it, SR1200; one the report writes too says which to keep, SR1253)
  both <- intersect(.levels_vars(lapply(.output_data_rows(out), function(r) r[["levels"]])), names(out$codelists))
  if (length(both)) {
    stop("report ", out$id, ": ", paste(both, collapse = ", "), " has both `levels:` (a data row) and ",
         "`codelists:`. Keep one: `codelists:` for the order and the labels, `levels:` for the order alone.",
         call. = FALSE)
  }
  attr(out, "from") <- from
  attr(out, "resolved") <- TRUE
  out
}

# A table's making cards (canon 12-01: fixed per kind, one per report,
# always first): a content that makes a table (table_plan()) and has no
# normalize_ard() takes one, first -- whatever layer writes the table, no
# study needs to write it.  Its provenance is the defaults' (the same
# whichever path makes the content).  The one rule for every path: the
# fold, a registry template's items (.tpl_expand_for()), its A use
# (.tpl_object()) and the sheets' program (tfl_table_code()).
#   `args`   the card's arguments: its defaults, or those the caller knows
#            (the sheets' guessed ones); read only when the card is added
#   `below`  the items a merge lays under `items` (a study's layers): a
#            normalize_ard() there is the content's, a table_plan() there
#            makes it a table's
.making_cards_first <- function(items, args = list(), below = list()) {
  if (inherits(items, "tfl_r")) return(items)
  fns <- function(x) if (inherits(x, "tfl_r")) character() else
    vapply(x %||% list(), function(it) if (is.character(it$fn) && length(it$fn) == 1L) it$fn else "", "")
  all_fns <- c(fns(items), fns(below))
  if (!"table_plan" %in% all_fns || "normalize_ard" %in% all_fns) return(items)
  c(list(tfl_item("normalize_ard", args, from = "defaults")), items)
}

# A series template's report folded: each item's `from` -- a verb the
# report writes is its own; else the chain's nearest card of that verb,
# "defaults" for its kind's standard_<kind>, "style:<name>" for another
# style definition, "template:<name>" for a definition of the template that
# is no style (.series_style_below(), which reads the chain before its
# params are filled) -- and, with `provenance`, each argument's
# (`arg_from`) and the item below, as a registry template's report has
# them (.content_provenance()).  A chain that cannot be read says none.
.series_provenance <- function(items, output, study, name, provenance = FALSE) {
  if (inherits(items, "tfl_r") || !length(items)) return(items)
  sb <- tryCatch(.series_style_below(study, name, output$kind %||% "table", output$id),
                 error = function(e) NULL)
  if (is.null(sb)) return(items)
  own <- if (inherits(output$content, "tfl_r")) list() else output$content %||% list()
  own <- Filter(function(it) inherits(it, "tfl_item"), own)
  chain <- sb$content
  own_fns <- vapply(own, function(it) as.character(it$fn), "")
  for (i in seq_along(items)) {
    fn <- items[[i]]$fn
    if (!is.character(fn) || fn %in% own_fns) next
    hit <- Filter(function(it) identical(it$fn, fn), chain)
    if (length(hit)) items[[i]]$from <- hit[[length(hit)]]$from
  }
  if (!isTRUE(provenance)) return(items)
  below <- .plan_merge_repeats(chain, output$id, quiet = TRUE)
  .content_provenance(items, own, list(list(content = chain)), below)
}

# A kind's style in the series (canon 12-07, 12-08): the standard page style
# and the kind's look, as one name (.tpl_name_in(): "page_standard+
# style_table") -- what a report of the kind written as its own
# items names, and the style a registry template's report folds on.
# .kind_look(): the look alone, whose cards are the study's defaults; NA
# for a listing (its look is its layout's)
.kind_look <- function(kind) {
  switch(kind %||% "table", table = "style_table", figure = "style_figure",
         NA_character_)
}
.kind_style <- function(kind) {
  lk <- .kind_look(kind)
  paste(c(.page_style_default, if (!is.na(lk)) lk), collapse = "+")
}
# (as a report writes it: `[<series>/page_standard, <series>/style_table]`)
.kind_style_shown <- function(kind, series = "<series>") {
  p <- .tpl_name_parts(paste0(series, "/", .kind_style(kind)))
  if (length(p) > 1L) paste0("[", paste(p, collapse = ", "), "]") else p
}
# (the study's page: the series' standard page style)
.page_style_default <- "page_standard"

# A report that names no template stops (canon 12-01 :520: a report uses
# one template), naming the style a report SPEC report takes: a classed
# condition, `tflspec_no_template` (`cnd$output_id`; of the family
# `tflspec_spec_form`), which tfl_check_spec() makes the report's row
.report_no_template_stop <- function(output, who) {
  # (a figure design's preset in the map form is the old bare name, P11)
  if (.fig_preset_named(output$template)) {
    .old_form_stop("template_preset", who,
                   was = sprintf("`template: {name: %s}` (a figure design's preset)", output$template$name))
  }
  msg <- sprintf(paste0("%s: report %s names no template: every report names one, `template: ",
                        "{name: <series>/<template>}`; a report written as its own code names its ",
                        "kind's page and look styles, `%s`."),
                 who, output$id %||% "?", .kind_style_shown(output$kind))
  stop(structure(class = c("tflspec_no_template", "tflspec_spec_form", "error", "condition"),
                 list(message = msg, call = NULL, output_id = output$id %||% NA_character_)))
}

# The cards of a table or a listing in the verbs' order, stably (P2): the
# program writes one call per verb in the schema's rank order.  Canon 12-01
# :530 (4): the inheritance order decides the merge (which card wins, root
# -> ... -> report); the stable sort keeps that order within one verb, so the
# written order is by rank.  A card with no rank (an object, a function of
# the study's) keeps its place after the ranked ones.
.report_fold_rank <- function(items) {
  if (inherits(items, "tfl_r") || length(items) < 2L) return(items)
  rk <- vapply(items, function(it) if (is.character(it$fn)) .verb_rank(it$fn) else NA_real_, 0)
  items[order(rk, seq_along(items), na.last = TRUE)]
}

# A report on a series template folded: tfl_template_resolve()'s fold as a
# report SPEC, its template marks dropped
.report_fold_series_tpl <- function(output, study) {
  out <- .tr_resolve(.output_to_list(output), study = .tr_study_of(study))
  # (a figure whose template names its content, `figure:`: its call takes
  # the resolved arguments, .fig_content_key())
  args <- if (!is.null(out$figure)) attr(out, "args")
  attr(out, "template") <- attr(out, "args") <- attr(out, "origins") <- NULL
  attr(out, "page_template") <- NULL
  if (!is.null(args)) attr(out, "args") <- args
  out
}

# The style a registry template's report folds on (Q-A): `name`, the
# definition of the study's series -- the report's `style` argument
# (a template with a `style` parameter: demog's), else its kind's
# its kind's page and look (the parameter's "standard" is that one); `set`, the
# registry template's own set of that name instead (stf_t02_demog's fixed
# look), NULL for none; `route`, where the name came from
# (.tpl_param_route()).
.registry_style <- function(output, t) {
  kind <- output$kind %||% "table"
  std <- .kind_style(kind)
  p <- t$params$style
  if (is.null(p)) return(list(name = std, set = NULL, route = NA_character_))
  args <- .tpl_spec_of(output)$args
  given <- if ("style" %in% names(args)) args$style
  if (isTRUE(p$fixed_value) && !is.null(given) && !identical(given, p$default)) {
    .ard_stop(sprintf("%s: template %s fixes its style (%s); leave `style` out.",
                      output$id, t$name, p$default))
  }
  route <- .tpl_param_route(p, if (!is.null(given)) list(given))
  nm <- if (is.null(given) || inherits(given, "tfl_unset")) p$default else given
  if (.is_old_style_name(nm)) .old_style_stop(nm, output$id, kind)
  own <- .tpl_own_style(t$name, nm)
  if (!is.null(own)) {
    own$content <- .content_for_kind(own$content, kind)
    return(list(name = nm, set = own, route = route))
  }
  if (is.null(nm) || identical(nm, "standard")) nm <- std
  list(name = nm, set = NULL, route = route)
}

# What a registry template's report folds on (.registry_style()): the
# chain of that style in the study's series, its cards one layer (a
# card its kind's look sets is the study's default, `from`
# "defaults"; another definition's "style:<name>", as the program's notes
# say them) and its page, with where each page value came from
.registry_below <- function(output, study) {
  ts <- .tpl_spec_of(output)
  t <- .tpl_get(ts$name, sprintf("%s: template:", output$id))
  sty <- .registry_style(output, t)
  kind <- output$kind %||% "table"
  if (!is.null(sty$set)) {
    content <- sty$set$content %||% list()
    page <- sty$set$page %||% list()
    from_page <- .page_from_over(character(), page, paste0("template:", ts$name))
  } else {
    sb <- .series_style_below(study, paste0(.report_fold_series(study, output$id), "/", sty$name),
                              kind, output$id, ts$name)
    content <- sb$content
    page <- sb$page
    from_page <- sb$from_page
  }
  layer <- list(data = list(), codelists = list(), content = content, page = list())
  list(layers = list(layer), acc = layer, range = content, page = page, from_page = from_page,
       style_name = sty$name, style_route = sty$route, own = !is.null(sty$set))
}

# The chain of a series definition (`<series>/<name>`) in the study's copy:
# its cards as items, read before the params are filled (.chain_card_item())
# -- a card its kind's look sets is the study's default, `from`
# "defaults"; another style definition's "style:<name>"; a definition that
# is no style (a layout) "template:<name>", as the program's notes say them
# -- its page and where each page value came from.  A definition the
# series has not got stops, naming it.
.series_style_below <- function(study, name, kind = "table", id = NULL, tpl = NULL) {
  series <- sub("/.*$", "", name)
  sdir <- .report_fold_dir(study, series)
  f <- tryCatch(.template_file(name, sdir), error = function(e) NULL)
  if (is.null(f)) {
    stop(sprintf("%s%s is not a definition of series %s (the study's copy: spec/series/%s/templates/%s.yml)%s.",
                 paste0(c(id, if (!is.null(tpl)) paste0("template ", tpl, "'s style")), collapse = ": "),
                 if (is.null(id) && is.null(tpl)) name else paste0(" ", sub("^[^/]*/", "", name)),
                 series, series, sub("^[^/]*/", "", name),
                 # (a study's copy made before this tflspec lacks the definition: copy again)
                 if (!is.null(sdir)) paste0("; ", .study_series_copy_hint(sdir, series)) else ""),
         call. = FALSE)
  }
  def <- .tpl_def(name, sdir)
  sr <- .tr_series(name, attr(def, "file"), sdir, paste(c(id, name), collapse = ": "))
  d <- .series_resolve(def, sr, .tr_study_of(study), name)
  fc <- attr(def, "from")$content %||% character()
  styles <- .chain_styles(def)
  cards <- d$content %||% list()
  content <- lapply(seq_along(cards), function(i) {
    it <- .chain_card_item(cards[[i]])
    w <- if (i <= length(fc)) fc[[i]] else NA_character_
    it$from <- if (is.na(w) || identical(w, .kind_look(kind))) "defaults" else
      if (w %in% styles) paste0("style:", w) else paste0("template:", w)
    it
  })
  list(content = content, page = d$page %||% list(), from_page = attr(def, "from")$page)
}

# A chain's card as an item before the params are filled
# (.series_style_below()): a card whose whole value is a param's "{name}"
# spot (`- plan_labels: "{labels}"`) has its arguments only once a report
# fills it, so here it is its function's card with none, its `id:` and
# `when:` kept; any other card is read as a report's card is
# (.item_from_list()).  The rule for every chain: a style's, a layout's.
.chain_card_item <- function(card) {
  fn <- .tpl_card_fn(card)
  v <- if (!is.na(fn)) card[[fn]]
  if (!(is.character(v) && length(v) == 1L && !is.na(v) &&
        grepl(paste0("^", .tr_ref_re, "$"), v, perl = TRUE))) {
    return(.item_from_list(card))
  }
  it <- tfl_item(fn, list(), when = card[["when"]])
  id <- .tpl_card_id(card[["id"]], .spec_read_file())
  if (!is.na(id)) it$id <- id
  it
}

# A report on a registry template (`template: {name: demog}`) folded (Q-A):
# the template's items over the style's cards (.registry_below(), one
# layer), the report's own over them, by the registry template's rules
# (its look under the layer for a template not yet migrated, what its stop
# values take out of the layer, the A use's lines after the call); the
# page the style's under the report's.
.report_fold_registry <- function(output, study, provenance = FALSE) {
  lb <- .registry_below(output, study)
  layers <- lb$layers
  acc <- lb$acc
  tpl <- .tpl_expand_for(output, study, lb, .merge_map(acc$codelists, output$codelists))
  acc <- list(data = list(), codelists = list(), content = list(), page = list())
  if (isTRUE(tpl$layered)) {
    # (a template whose set has its `extends`, canon 1.27: its items over the
    # style's; what a parameter's stop value turns off taken out first)
    layers <- .tpl_strip_lower(layers, tpl$strip, tpl$x$content)
    tl <- list(data = tpl$x$data %||% list(), codelists = list(), content = tpl$x$content, page = list())
    for (l in rev(c(list(tl), layers$layers))) acc <- .layer_over(acc, l)
    tpl$removed <- layers$removed
    layers <- c(list(tl), layers$layers)
  } else {
    # (a template not yet migrated: its look under the style's cards, which
    # say the look and win, the rest over them)
    look <- vapply(tpl$x$content, .tpl_is_look, NA)
    tlook <- list(data = list(), codelists = list(), content = tpl$x$content[look], page = list())
    tl <- list(data = tpl$x$data %||% list(), codelists = list(), content = tpl$x$content[!look], page = list())
    for (l in rev(c(list(tl), layers, list(tlook)))) acc <- .layer_over(acc, l)
    layers <- c(list(tl), layers, list(tlook))
  }
  output$ard <- .merge_ard(tpl$x$ard, output$ard, output$id %||% "the report")
  # a figure's design: its settings (`plot:`) under the report's own
  if (!is.null(tpl$x$plot)) output$plot <- .tpl_plot_over(tpl$x$plot, output$plot)
  own <- list(data = output$data %||% list(), codelists = output$codelists,
              content = output$content, page = output$page)
  # a figure template and the report's own data steps: the report's steps,
  # then the template's call steps
  composed <- .tpl_composes(own$data, tpl$x)
  if (composed) own$data <- .tpl_compose_data(own$data, tpl$x, output$id, tpl$name)
  below <- acc$content
  if (.content_cards(own$content, output$kind)) {
    # content objects (canon 11-28): the items below go into each object the
    # page places that is of the report's kind
    placed <- .placed_objects(output)
    own$content <- lapply(own$content, function(card) {
      if (!.content_is_object(card) || !card$fn %in% placed ||
          !identical(.card_kind(card, output$kind), output$kind %||% "table")) return(card)
      card$items <- .merge_content(below, .stub_keep_name(card$items, below))
      card
    })
    acc$content <- list()
  } else {
    own$content <- .hdr_keep_stub(.stub_keep_name(own$content, below), below)
  }
  acc <- .layer_over(acc, own)
  if (!inherits(acc$content, "tfl_r")) {
    prov <- .content_provenance(acc$content, output$content, layers, below)
    # what the program writes after the template's call (the A use)
    r <- .tpl_rest(prov, tpl$name, tpl$x$content, layered = isTRUE(tpl$layered))
    # (the report's analysis set on its data, `data: {population: SAF}`, is no
    # data of its own: the template's data says the same set, A2)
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
                                     style = lb$style_name, removed = tpl$removed,
                                     routes = .tpl_routes(tpl, lb, output, prov))
    if (isTRUE(provenance)) acc$content <- prov
  }
  output$data <- if (length(acc$data)) acc$data else output$data
  # (the report's own code lists: no layer gives one)
  output$codelists <- .codelists_read(acc$codelists, own$codelists, output)
  if (!is.null(tpl$x$codelists)) output$codelists <- .tpl_add_codelists(acc$codelists, tpl$x$codelists)
  output$content <- acc$content
  output$page <- .page_over(lb$page, own$page)
  attr(output, "from") <- list(page = .page_from_over(lb$from_page, own$page, "report"))
  output
}

# `from` (P13: page key -> definition) after the page layer `over` of the
# definition `nm` (.page_over()'s rules: a setting by argument, a band by its
# blocks and lines, an unnamed sequence of lines replacing the body or the
# block, `!unset` taking a key, band, block or line away -- recorded as set by
# `nm`, its entries below gone)
.page_from_over <- function(from, over, nm) {
  from <- from %||% character()
  if (.tpl_is_unset(over)) return(character())
  if (!is.list(over) || !length(over)) return(from)
  under <- function(prefix) startsWith(names(from), paste0(prefix, "."))
  for (k in names(over)) {
    v <- over[[k]]
    if (is.null(v)) next
    whole <- .tpl_is_unset(v) || !is.list(v)
    if (!k %in% .page_bands) {
      if (whole || !.is_map(v)) from <- from[!under(k)]
      from[[k]] <- nm
      if (!whole && .is_map(v)) for (a in names(v)) if (!is.null(v[[a]])) from[[paste0(k, ".", a)]] <- nm
      next
    }
    if (whole) {
      from <- from[!under(k)]
      from[[k]] <- nm
      next
    }
    from[[k]] <- nm
    if (is.null(names(v))) {
      body <- grepl(paste0("^", k, "[.][^.]+$"), names(from)) &
        !names(from) %in% paste0(k, ".", .page_blocks)
      from <- from[!body]
      for (n in seq_along(v)) from[[paste0(k, ".", n)]] <- nm
      next
    }
    for (b in names(v)) {
      w <- v[[b]]
      if (is.null(w)) next
      if (!b %in% .page_blocks) {
        from[[paste0(k, ".", b)]] <- nm
        next
      }
      kb <- paste0(k, ".", b)
      if (.tpl_is_unset(w) || !is.list(w) || is.null(names(w))) from <- from[!under(kb)]
      from[[kb]] <- nm
      if (!.tpl_is_unset(w) && is.list(w)) {
        lines <- .page_lines_norm(w)
        for (n in names(lines)) if (!is.null(lines[[n]])) from[[paste0(kb, ".", n)]] <- nm
      }
    }
  }
  from
}

# A folded page as a resolved page (what tfl_resolve_output()'s page is):
# its `!unset` markers taken out -- a body line whose cells they all take
# is no line (.page_unset_lines_drop()) --, its settings and the bands'
# `first:` / `last:` blocks the configuration, the bands' numbered lines
# the body between them (.page_resolve())
.report_fold_page <- function(page) {
  # (`page: !unset`, the whole page taken away: no page of its own left)
  if (inherits(page, "tfl_unset")) return(list())
  pg <- .drop_unset(.page_unset_lines_drop(.page_style_norm(page %||% list())))
  if (!is.list(pg) || !length(pg)) return(list())
  sp <- .report_fold_page_split(pg)
  .page_resolve(sp$cfg, NULL, sp$own)
}

# A folded page (no `!unset` left) split: `cfg`, its settings and the bands'
# blocks; `own`, the bands' body lines
.report_fold_page_split <- function(pg) {
  cfg <- pg[setdiff(names(pg), .page_bands)]
  own <- list()
  for (b in intersect(names(pg), .page_bands)) {
    v <- pg[[b]]
    if (!is.list(v) || !length(v)) next
    if (is.null(names(v))) v <- .page_lines_norm(v)
    blk <- intersect(names(v), .page_blocks)
    if (length(blk)) cfg[[b]] <- v[blk]
    body <- v[setdiff(names(v), .page_blocks)]
    if (length(body)) own[[b]] <- body
  }
  list(cfg = cfg, own = own)
}

# A report's configuration as the fold gives it, for its program's split
# (the setup's objects, P3): `page`, the chain's settings and fixed lines
# (no report over them); `bands`, for header and footer, the definition
# that last changes its fixed lines or its look, `rtf_<band>`
# (.band_object_re(); NA: none), the chain's order deciding; `name`, the
# header's
.report_fold_style <- function(output, study) {
  ts <- .tpl_spec_of(output)
  if (is.null(ts)) .report_no_template_stop(output, ".report_fold_style()")
  if (.tpl_is_file_name(ts$name)) {
    def <- .tpl_def(ts$name, .report_fold_dir(study, sub("/.*$", "", ts$name)))
    chain <- attr(def, "chain")
    from <- attr(def, "from")$page
    page <- def$page
  } else {
    lb <- .registry_below(output, study)
    from <- lb$from_page %||% character()
    chain <- unique(unname(from))
    page <- lb$page
  }
  pg <- .drop_unset(.page_style_norm(page %||% list()))
  cfg <- if (is.list(pg) && length(pg)) .report_fold_page_split(pg)$cfg else list()
  bands <- vapply(c(header = "header", footer = "footer"), function(b) {
    hit <- from[grepl(.band_object_re(b), names(from))]
    if (!length(hit)) return(NA_character_)
    hit[[which.max(match(hit, chain))]]
  }, "")
  list(name = bands[["header"]], set = list(page = cfg), bands = bands)
}

# The page keys (`from`'s names, P13: .page_from_over()) that make a band's
# setup object what it is: the band's fixed lines (`<band>.first`,
# `<band>.last` and their lines) and its look (`rtf_<band>` and its
# arguments).  The one rule of both sides: the last definition of a report's
# chain to set one of them is the object its program names
# (.report_fold_style()); the setup writes that object from that
# definition's chain (.setup_band_styles(), .study_setup_code()).
.band_object_re <- function(band) {
  sprintf("^(%s[.](first|last)|rtf_%s)([.]|$)", band, band)
}

# The styles the setup code writes each band's object for (P3), by band
# (`header`, `footer`): the style definitions of the study's series
# (.report_fold_series()) whose own page changes that band's fixed lines or
# its look (.band_object_re()) -- header_standard for every report whose
# header `standard` changes last.  A layout is none: a report whose band a
# layout changes last writes its band itself (.page_split()).
.setup_band_styles <- function(study, series = NULL) {
  if (is.null(series)) {
    series <- .report_fold_series(study, fn = "the study's setup (.setup_style_names())",
                                  name_with = paste0("the setup is written for one series: copy one, or write ",
                                                     "the report's setup with its template (`<series>/<template>`)"))
  }
  sdir <- .report_fold_dir(study, series)
  dir <- if (!is.null(sdir)) .series_templates_dir(file.path(.study_series_root(sdir), series)) else
    .series_templates_dir(tfl_series_dir(series))
  # (kept while the folder's files are as they were: every report's
  # program asked again, each definition read again, tflspec#1377)
  fs <- list.files(dir, "[.]yml$", full.names = TRUE)
  key <- paste(c(series, sdir %||% "", dir, fs, .file_md5(fs)), collapse = "\r")
  hit <- .setup_band_memo[[key]]
  if (!is.null(hit)) return(hit)
  said <- FALSE
  out <- withCallingHandlers(.setup_band_styles_of(fs, series, sdir),
                             warning = function(w) said <<- TRUE,
                             message = function(m) said <<- TRUE)
  if (!said && !anyNA(.file_md5(fs))) {
    if (length(.setup_band_memo) > 100L) rm(list = ls(.setup_band_memo, all.names = TRUE), envir = .setup_band_memo)
    .setup_band_memo[[key]] <- out
  }
  out
}
.setup_band_memo <- new.env(hash = TRUE, parent = emptyenv())

.setup_band_styles_of <- function(fs, series, sdir) {
  out <- list(header = character(), footer = character())
  for (f in fs) {
    nm <- sub("[.]yml$", "", basename(f))
    y <- tryCatch(.tpl_def_read(f, .series_handlers()), error = function(e) NULL)
    pg <- if (is.list(y)) y[["page"]]
    if (!is.list(pg)) next
    keys <- names(tryCatch(.page_from_over(character(), pg, nm), error = function(e) character()))
    bands <- Filter(function(b) any(grepl(.band_object_re(b), keys)), names(out))
    if (!length(bands)) next
    # (a style only: its object is built from its chain, .style_def_page())
    def <- tryCatch(.tpl_def(paste0(series, "/", nm), sdir), error = function(e) NULL)
    if (is.null(def) || !identical(attr(def, "style"), nm)) next
    for (b in bands) out[[b]] <- c(out[[b]], nm)
  }
  lapply(out, sort)
}

# The configurations the setup code writes a header or a footer for (P3):
# the styles of .setup_band_styles(), either band
.setup_style_names <- function(study, series = NULL) {
  sort(unique(unlist(.setup_band_styles(study, series), use.names = FALSE)))
}

# What the study's setup code says for a report (the report as read, before
# it is folded): `page_study`: the study's font and size the report does not
# say and its configuration does not change (the setup's options() give
# them); `tokens_study`: the study's tokens the report does not say;
# `cfg_flat`: the report's configuration (its chain's page, .report_fold_style())
# as a resolved page; `band_obj`: the setup's objects holding the
# configuration's header and footer, each named after the definition that
# last changes that band's fixed lines or its look (P3, .band_object_re()),
# when the setup writes one for it (.setup_band_styles()); `band_style_cfg`:
# their look.
.page_split <- function(output, study) {
  if (isTRUE(attr(output, "resolved")) || is.null(study)) {
    .ard_stop(paste0("tfl_report_code(setup = TRUE): give the report as read ",
                     "(tfl_read_output(), not resolved) and its `study`."))
  }
  cfg <- .report_fold_style(output, study)
  cfg_pg <- .page_config_flat(cfg$set)
  # (a report that names its series reads that series: its setup, with two copies too)
  series <- .report_named_series(output)
  study_pg <- .page_config_flat(list(page = .study_default_page(study, series)))
  own <- output$page %||% list()
  said <- function(key, sub = NULL) {
    v <- own[[key]]
    if (!is.null(sub)) v <- if (.is_map(v)) v[[sub]] else NULL
    !is.null(v) && length(v) > 0L
  }
  font_of <- function(p) .page_args(p$rtf_document)$font_table
  lang_of <- function(p) .page_args(p$rtf_document)$font_lang
  size_of <- function(p) .page_style(p)$font_size_half_points
  same <- function(get) identical(get(cfg_pg), get(study_pg))
  page_study <- c(
    if (length(font_of(study_pg)) && same(font_of) && !said("rtf_document", "font_table")) "font",
    if (length(lang_of(study_pg)) && same(lang_of) && !said("rtf_document", "font_lang")) "font_lang",
    if (!is.null(size_of(study_pg)) && same(size_of) && !said("rtf_style", "font_size_half_points") &&
        !said("rtf_default_format", "font_size_half_points")) "font_size_half_points")
  tokens_study <- setdiff(names(.study_tokens(study)), names(.page_args(output$tokens)))
  bands <- c(header = "header", footer = "footer")
  made <- .setup_band_styles(study, series)
  obj <- list()
  for (b in bands) {
    nm <- cfg$bands[[b]]
    if (!is.na(nm) && nm %in% made[[b]]) obj[[b]] <- .setup_band_object(b, nm)
  }
  list(page_study = page_study, tokens_study = tokens_study, cfg_flat = cfg_pg,
       band_obj = obj, band_style_cfg = lapply(bands, function(b) .band_style(cfg_pg, b)))
}
