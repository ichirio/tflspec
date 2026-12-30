# ---- the study's page configurations ------------------------------------------
#
# A page is complete in a style of the study's copy of its series
# (spec/series/<series>/templates/<name>.yml, its `page:`; standard,
# style_table, page_small ...): every setting function -- rtf_page,
# rtf_style, rtf_document, rtf_tables, rtf_figures, rtf_titles,
# rtf_footnotes, rtf_header, rtf_footer -- and the fixed lines of the four
# bands, header, footer, titles, footnotes, in two blocks, `first` and
# `last` (plain lines are `first`).  A report's page is the page of its
# template's chain, changed by the template's and the report's own `page:`:
# key by key, a band by its blocks, a line by its cells (`!unset` takes one
# away).  A band prints three blocks: the `first` lines, the body (the
# template's and the report's lines), the `last` lines.

.page_bands <- c("header", "footer", "titles", "footnotes")
.page_blocks <- c("first", "last")
.page_setting_keys <- c("rtf_page", "rtf_style", "rtf_document", "rtf_tables", "rtf_figures",
                        "rtf_titles", "rtf_footnotes", "rtf_header", "rtf_footer")
# (`book_page: false` takes the book page's line (the footer line that holds only the {BOOK_PAGE} slot) out
# of the page; absent or true: the page's own lines stand; tflspec#1369)
.page_config_keys <- c(.page_setting_keys, "book_page", .page_bands)

# A band's lines as a map by line number: a sequence is numbered from 1
.page_lines_norm <- function(x) {
  if (is.null(x) || inherits(x, "tfl_unset") || !is.list(x) || !length(x)) return(list())
  if (is.null(names(x))) names(x) <- as.character(seq_along(x))
  x
}

# A configuration's band as its blocks: plain lines are `first`; a map with
# `first` and / or `last` holds the blocks.
.page_config_band <- function(x, band, who) {
  if (is.null(x) || inherits(x, "tfl_unset")) return(NULL)
  if (!is.list(x)) {
    stop(sprintf("%s: page: %s is lines (by number) or a map of the blocks first and last.",
                 who, band), call. = FALSE)
  }
  nm <- names(x)
  if (length(nm) && all(nm %in% .page_blocks)) {
    # (a block's `!unset` kept: the study's page takes that block away from
    # the set below, .page_band_over(); .drop_unset() removes it then)
    out <- lapply(x, function(b) if (inherits(b, "tfl_unset")) b else .page_lines_norm(b))
    return(out[vapply(out, function(b) inherits(b, "tfl_unset") || length(b) > 0L, NA)])
  }
  if (length(nm) && any(nm %in% .page_blocks)) {
    stop(sprintf("%s: page: %s mixes numbered lines and the blocks first / last; a configuration's lines are its blocks.",
                 who, band), call. = FALSE)
  }
  lines <- .page_lines_norm(x)
  if (length(lines)) list(first = lines) else NULL
}

# A page set (`y`: `{page: {...}}`, as a series style's file holds it; `who`
# names it) as its page: complete, its
# keys a closed list, its bands in blocks (an `!unset` takes nothing
# away from a complete page: none is kept)
.page_set_read <- function(y, who) {
  if (is.null(y)) y <- list()
  if (!is.list(y) || (length(y) && !.is_map(y))) {
    stop(who, ": a page set is a map, `page:` its page.", call. = FALSE)
  }
  bad <- setdiff(names(y), "page")
  if (length(bad)) {
    stop(sprintf("%s: a page set holds `page:` only, not %s.", who,
                 paste(sQuote(bad, FALSE), collapse = ", ")), call. = FALSE)
  }
  .drop_unset(.page_config_check(.calls_in(y$page %||% list()), who))
}

# A page configuration's keys checked (`who` names it): a closed list, its
# bands in blocks; an `!unset` (the study's page's: a key, a band, a block,
# a line it takes away from the set) kept as it is
.page_config_check <- function(pg, who) {
  if (is.null(pg)) return(list())
  if (!is.list(pg)) stop(who, ": page: is a map of the page's keys.", call. = FALSE)
  pg <- .page_old_format_check(pg, who)
  if ("tokens" %in% names(pg)) {
    .old_form_stop("report_page_tokens", who)
  }
  bad <- setdiff(names(pg), .page_config_keys)
  if (length(bad)) {
    stop(sprintf("%s: page: has no key %s; a page configuration holds %s.", who,
                 paste(sQuote(bad, FALSE), collapse = ", "),
                 paste(.page_config_keys, collapse = ", ")), call. = FALSE)
  }
  for (b in intersect(.page_bands, names(pg))) {
    if (!inherits(pg[[b]], "tfl_unset")) pg[[b]] <- .page_config_band(pg[[b]], b, who)
  }
  pg
}

# The study's tokens, a map NAME -> text, lowest layer first: the company's,
# spec/options.yml `tokens:`; the study's fields, STUDY_* (.study_field_tokens());
# study.yml `tokens:` (a report's own top-level `tokens:` goes over all three,
# .tokens_resolve()).  `fields = FALSE`: without the STUDY_* tokens -- the
# sheets' study rows, which carry study.yml over options.yml and never the
# fields (the importer drops a STUDY_* row)
.study_tokens <- function(study, fields = TRUE) {
  tk <- study$study$tokens
  if (!is.null(tk) && length(tk) && !.is_map(tk)) {
    stop("study.yml: tokens: is a map ({NAME: text}).", call. = FALSE)
  }
  base <- study$options$tokens
  fld <- if (fields) .study_field_tokens(study$study) else list()
  if (!length(tk) && !length(base) && !length(fld)) return(list())
  .merge_map(.merge_map(.page_args(base %||% list()), fld), .page_args(tk %||% list()))
}

# `tokens =` of the report functions as a map NAME -> text (none: an empty
# list); one name a text
.tokens_arg <- function(tokens, who) {
  if (is.null(tokens) || !length(tokens)) return(list())
  tk <- as.list(tokens)
  ok <- !is.null(names(tk)) && all(nzchar(names(tk))) && !anyDuplicated(names(tk)) &&
    all(vapply(tk, function(v) is.atomic(v) && length(v) == 1L && !is.na(v) && !is.object(v), NA))
  if (!ok) stop(who, ": `tokens` is a named list of text (list(NAME = \"text\")).", call. = FALSE)
  lapply(tk, as.character)
}

# The report's layer of the tokens: its own `tokens:` and `tokens =` (one
# layer; the one place both are read).  A name in both stops, naming the
# token and the report.  A report as read keeps both in `$tokens`; a
# resolved one (its `$tokens` the merged set) says which names its own layer
# had (attribute `tokens_own`), and `tokens =` wins over the study's.
.tokens_report_layer <- function(output, tokens, who = "tokens =") {
  tk <- .tokens_arg(tokens, who)
  if (!length(tk)) return(output)
  id <- output$id %||% "?"
  resolved <- isTRUE(attr(output, "resolved"))
  own <- if (resolved) attr(output, "tokens_own") else names(output$tokens)
  both <- intersect(names(tk), own)
  if (length(both)) {
    stop(sprintf("%s: %s is in the report's tokens: and in tokens =; keep one (report %s).",
                 who, both[1L], id), call. = FALSE)
  }
  output$tokens <- .merge_map(output$tokens %||% list(), tk)
  if (resolved) attr(output, "tokens_own") <- c(own, names(tk))
  output
}

# `tokens =` for a report function: the report's layer (.tokens_report_layer());
# a report of the sheets has no such layer
.tokens_for_spec <- function(spec, tokens, who) {
  if (is.null(tokens) || !length(tokens)) return(spec)
  if (!inherits(spec, "tfl_output")) {
    stop(who, ": `tokens =` is for a YAML report (a tfl_output); a report of the sheets ",
         "gives its tokens in the tokens sheet.", call. = FALSE)
  }
  .tokens_report_layer(spec, tokens, who)
}

# The merged tokens of a report as read (the report's layer, `$tokens`, over
# the study's: study.yml's and the STUDY_* fields, then options.yml's, .study_tokens()):
# `$tokens` of the resolved report.  The names of the report's own layer
# are kept (attribute `tokens_own`).  A token its page says that none of
# them gives takes the series' default, its series copies' options.yml
# `tokens:` (study$series_tokens, .study_series_tokens()): study first, then
# the series' default.  Only such a token: the study's setup and a page that
# does not say it are as before.
.tokens_resolve <- function(output, study) {
  own <- output$tokens %||% list()
  tk <- .merge_map(.study_tokens(study), own)
  dflt <- .page_args(study$series_tokens)
  if (length(dflt)) {
    miss <- .page_missing_tokens(output$page %||% list(), tk, .report_page_value_cols(output))$token
    take <- intersect(unique(miss), names(dflt))
    if (length(take)) tk <- c(tk, dflt[take])
  }
  output$tokens <- if (length(tk)) tk
  attr(output, "tokens_own") <- names(own)
  output
}

# The tokens of the study's fields (`study`, study.yml as a list): the fields
# marked `token: true` in inst/spec/study_fields.yml (tfl_study_fields()), each
# as STUDY_<FIELD upper-cased> (`study_id` -> STUDY_ID, `title` ->
# STUDY_TITLE).  Only the mark decides: no field name is here, and a field
# without it -- a scalar one too -- makes no token.  A field with no value in
# the study makes none.  The value is text.
.study_field_tokens <- function(study) {
  out <- list()
  if (!is.list(study)) return(out)
  f <- .study_fields_table()
  f <- f[f$token, , drop = FALSE]
  for (i in seq_len(nrow(f))) {
    v <- study[[f$key[i]]]
    if (is.object(v) || !is.atomic(v) || length(v) != 1L || is.na(v)) next
    out[[f$token_name[i]]] <- as.character(v)
  }
  out
}

# The style definitions of a series (`series`; NULL: the package's own,
# tflspec_v1 -- a study's reports read its one series, .report_fold_series()):
# the definitions in its templates folder -- the study's copy, the series
# folders' -- that are styles (a style's keys only, name, label, extends,
# page, figure_style, and a page of its own or its chain's:
# .tpl_style_flags())
.style_def_names <- function(series = NULL, study_dir = NULL) {
  series <- series %||% .style_series_default
  dirs <- c(if (is.character(study_dir) && length(study_dir) == 1L && !is.na(study_dir))
              .series_templates_dir(file.path(.study_series_root(study_dir), series)),
            .series_templates_dir(file.path(.series_search_dirs(), series)))
  files <- unlist(lapply(dirs[nzchar(dirs) & dir.exists(dirs)], list.files, pattern = "[.]yml$",
                         full.names = TRUE))
  files <- files[!duplicated(basename(files))]
  keep <- vapply(files, function(f) {
    y <- tryCatch(.tpl_def_read(f, .series_handlers()), error = function(e) NULL)
    if (!is.list(y) || !.tpl_is_style_def(y)) return(FALSE)
    nm <- sub("[.]yml$", "", basename(f))
    sd <- if (length(dirs) > 1L && startsWith(f, dirs[[1L]])) study_dir
    d <- tryCatch(.tpl_def(paste0(series, "/", nm), sd), error = function(e) NULL)
    identical(attr(d, "style"), nm)
  }, NA)
  sort(sub("[.]yml$", "", basename(files[keep])))
}

# The line numbers the sheets give a configuration's band lines, by the
# configuration alone (review 2026-12-06 C, M1): the `first` lines 1, 2, ...
# in order; the `last` lines at the top, ending at 99 (one last line: 99).
# A report's row with one of these numbers changes that fixed line (an
# override, `(none)` its `!unset`); any other number is a body line, so the
# import reads the rows back without the old file.  list(first = , last = ):
# the number by the line's key.
.cfg_numbers <- function(blocks) {
  first <- as.character(names(.page_sorted(blocks$first %||% list())))
  last <- as.character(names(.page_sorted(blocks$last %||% list())))
  if (length(first) + length(last) > 99L) {
    stop("a page configuration's band has more than 99 fixed lines; the sheets number them 1 to 99.",
         call. = FALSE)
  }
  list(first = stats::setNames(as.list(as.character(seq_along(first))), first),
       last = stats::setNames(as.list(as.character(99L - rev(seq_along(last)) + 1L)), last))
}

# A band's lines in order: a map by line number, sorted by the number
.page_sorted <- function(m) {
  m <- .page_args(m)
  if (!length(m)) return(m)
  m[order(suppressWarnings(as.numeric(names(m))))]
}

# A report's own band: the lines by number are the body; the keys `first` and
# `last` change the configuration's blocks line by line.
.page_own_band <- function(x) {
  out <- list(first = NULL, body = list(), last = NULL)
  if (is.null(x) || !is.list(x)) return(out)
  if (is.null(names(x))) x <- .page_lines_norm(x)
  nm <- names(x)
  for (blk in .page_blocks) {
    v <- x[[blk]]
    out[blk] <- list(if (inherits(v, "tfl_unset")) v else if (!is.null(v)) .page_lines_norm(v))
  }
  out$body <- .page_args(x[!nm %in% .page_blocks])
  out
}

# A report's page (the settings and tokens) over its configuration, and the
# bands' three blocks put in order -- the configuration's `first` lines, the
# body, its `last` lines -- as one numbered map: what every reader of a
# resolved report's `page:` reads.  `tokens`: the study's, under the
# report's.
.page_resolve <- function(cfg, tokens, own) {
  cfg <- cfg %||% list()
  own <- own %||% list()
  settings <- .merge_map(.page_old_format_check(cfg[setdiff(names(cfg), .page_bands)]),
                         .page_old_format_check(own[setdiff(names(own), c(.page_bands, "tokens"))]))
  out <- if (is.list(settings)) settings else list()
  tk <- .merge_map(as.list(tokens %||% list()), own$tokens)
  if (length(tk)) out$tokens <- tk
  for (b in .page_bands) {
    o <- own[[b]]
    if (inherits(o, "tfl_unset")) next
    blocks <- .page_config_band(cfg[[b]], b, "the page configuration") %||% list()
    blocks <- lapply(blocks, function(v) if (inherits(v, "tfl_unset")) list() else v)
    first <- blocks$first %||% list()
    last <- blocks$last %||% list()
    ob <- .page_own_band(o)
    first <- if (inherits(ob$first, "tfl_unset")) list() else .merge_map(first, ob$first)
    last <- if (inherits(ob$last, "tfl_unset")) list() else .merge_map(last, ob$last)
    body <- Filter(Negate(is.null), lapply(.page_sorted(ob$body), .page_line_drop))
    lines <- c(unname(.page_sorted(first)), unname(body), unname(.page_sorted(last)))
    if (length(lines)) out[[b]] <- stats::setNames(lines, seq_along(lines))
  }
  # the book page: the footer's line that holds the slot alone, away for `book_page: false`
  bp <- out$book_page
  out$book_page <- NULL
  if (identical(bp, FALSE) && length(out$footer)) {
    slot_only <- function(l) is.list(l) && length(l) > 0L &&
      all(vapply(l, function(cell) identical(as.character(unlist(cell)), "{BOOK_PAGE}"), NA))
    keep <- Filter(Negate(slot_only), unname(out$footer))
    out$footer <- if (length(keep)) stats::setNames(keep, seq_along(keep)) else NULL
  }
  out
}

# ---- the layers of a report's page ---------------------------------------------
#
# The page step layers as the other steps do (PRINCIPLES 2, 11-28): the
# study's page settings (the set `style:` chooses) < the template's `page:`
# (the defaults, the report's shape) < the report's `page:` < force.  One
# layer over another changes only what it writes: a call's arguments
# (rtf_page, rtf_style ...) and `tokens` by name, a band by its blocks and
# its lines by number, a line by its cells.  An unnamed sequence of lines
# replaces the body of that band (or that block) on purpose.  `~` says
# nothing; `!unset` stays a marker over the layers, so it can still drop a
# cell, a line, a block or a band of a layer below: .page_resolve(), the
# final step over the page settings, takes the markers out.

# A page layer over the page below it (template < report, report < force)
.page_over <- function(base, over) {
  if (inherits(over, "tfl_unset")) return(over)
  if (is.null(over) || !is.list(over) || !length(over)) return(base)
  if (is.null(base) || inherits(base, "tfl_unset") || !is.list(base) || !length(base)) return(over)
  base <- .page_old_format_check(base)
  over <- .page_old_format_check(over)
  for (k in names(over)) {
    v <- over[[k]]
    if (is.null(v)) next
    base[k] <- list(if (k %in% .page_bands) .page_band_over(base[[k]], v) else .page_keep_over(base[[k]], v))
  }
  base
}

# A map over a map by name, recursively, its `!unset` kept as a marker (not
# a removed key: the layer below the base may still have the key); a
# value that is not a map replaces
.page_keep_over <- function(base, over) {
  if (is.null(over)) return(base)
  # (a `!series` / `!study` / `!fixed` marker is one value, not a map of
  # arguments, on either side: review 2026-12-06 C, L1)
  if (!.is_map(over) || !.is_map(base) || .page_is_ref(over) || .page_is_ref(base)) return(over)
  for (k in names(over)) {
    v <- over[[k]]
    if (is.null(v)) next
    base[k] <- list(.page_keep_over(base[[k]], v))
  }
  base
}

# Is `x` a series tag's marker (`!series`, `!study`, `!fixed`), which
# .series_resolve() replaces by its value?
.page_is_ref <- function(x) inherits(x, c("tfl_series_ref", "tfl_study_ref", "tfl_fixed_ref"))

# A band (or one block of a band) over the one below: its blocks `first`
# and `last` one by one, its lines by number, a line by its cells; an
# unnamed sequence replaces the numbered lines (the blocks stay)
.page_band_over <- function(base, over, blocks = TRUE) {
  if (inherits(over, "tfl_unset") || !is.list(over) || .page_is_ref(over)) return(over)
  if (is.null(base) || inherits(base, "tfl_unset") || !is.list(base) || .page_is_ref(base)) return(over)
  base <- .page_lines_norm(base)
  if (is.null(names(over))) {
    keep <- if (blocks) base[intersect(names(base), .page_blocks)] else list()
    return(c(keep, .page_lines_norm(over)))
  }
  for (k in names(over)) {
    v <- over[[k]]
    if (is.null(v)) next
    base[k] <- list(if (blocks && k %in% .page_blocks) {
      .page_band_over(base[[k]], v, blocks = FALSE)
    } else .page_keep_over(base[[k]], v))
  }
  base
}

# A body line with its `!unset` cells taken out; a line left with no cell
# is no line
.page_line_drop <- function(line) {
  if (!.is_map(line)) return(line)
  line <- .drop_unset(line)
  if (length(line)) line
}

# A page's body lines that `!unset` leaves with no cell taken out, before its
# markers are (.report_fold_page(): .drop_unset() would leave such a line
# empty, a blank line): a line left with no cell is no line, as
# .page_line_drop() says.  A line written with no cell (`{}`, a blank line)
# stays, and so do the blocks `first:` / `last:` (the configuration's lines,
# the setup's objects).
.page_unset_lines_drop <- function(page) {
  if (!is.list(page) || inherits(page, "tfl_unset")) return(page)
  emptied <- function(line) {
    if (!.is_map(line)) return(FALSE)
    un <- vapply(line, inherits, NA, "tfl_unset")
    cell <- names(line) %in% .page_cells
    any(un & cell) && !any(!un & cell)
  }
  for (b in intersect(names(page), .page_bands)) {
    v <- page[[b]]
    if (!is.list(v) || inherits(v, "tfl_unset") || !length(v)) next
    body <- if (is.null(names(v))) rep(TRUE, length(v)) else !names(v) %in% .page_blocks
    gone <- body & vapply(v, emptied, NA)
    if (any(gone)) page[[b]] <- v[!gone]
  }
  page
}

# the cells of a band's line
.page_cells <- c("left", "center", "right")

# The page layers of a report as read: `style` (the page settings of its
# set), `template` (the template's `page:`, its "{name}" filled; NULL for a
# report on no template, or on a registry template, which writes no page)
# and `report` (its own `page:`)
.page_layers_of <- function(output, study) {
  ts <- .tpl_spec_of(output)
  tpl <- if (!is.null(ts) && grepl("/", ts$name, fixed = TRUE)) {
    # (its code lists' references to the study's read first, as
    # tfl_resolve_output() reads them before the template)
    output$codelists <- .codelists_refs(output$codelists, study$codelists, output$id,
                                        "tfl_page_origins()")
    attr(.tr_resolve_of(output, study), "page_template")
  }
  list(style = .report_fold_style(output, study)$set$page %||% list(), template = tpl,
       report = output$page)
}

#' Where each field of a report's page comes from
#'
#' `tfl_page_origins()` resolves a report's page as [tfl_resolve_output()]
#' does -- the page settings of the report's style (from its template) < the
#' template's `page:` < the report's `page:` -- and says, for each resolved
#' field, which layer gave it: a call's argument (`rtf_page`
#' `margin_left_in`), a token, or a cell of a band's line.  A band's lines
#' are numbered as the resolved page numbers them: the page settings'
#' `first` lines, the body (the template's and the report's lines), the
#' page settings' `last` lines.
#'
#' @param output A `tfl_output` as read from its file (not resolved).
#' @param study The study, read with [tfl_read_study_spec()] (a
#'   `tfl_study_spec`; not its folder).
#' @return A data frame, one row a resolved field: `key` (a band, a
#'   setting function or `tokens`), `block` (`"first"`, `"body"` or
#'   `"last"` for a band's line, else `NA`), `line` (the line's number in
#'   the resolved band, else `NA`), `name` (the cell, `left` / `center` /
#'   `right`, or the argument or token name), `value` (as text) and
#'   `origin` (`"style"`, `"template"`, `"report"`, or `"study"` for a token
#'   of study.yml).
#' @examples
#' d <- system.file("extdata", "spec-yaml", package = "tflspec")
#' s <- tfl_read_study_spec(d)
#' tfl_page_origins(tfl_read_outputs(d)[["T-14-1-1"]], s)
#' @export
tfl_page_origins <- function(output, study) {
  if (!inherits(output, "tfl_output")) stop("tfl_page_origins(): `output` is a tfl_output.", call. = FALSE)
  if (!inherits(study, "tfl_study_spec")) stop("tfl_page_origins(): `study` is a tfl_study_spec.", call. = FALSE)
  if (isTRUE(attr(output, "resolved"))) {
    stop("tfl_page_origins(): give the report as read (tfl_read_output(), not resolved).", call. = FALSE)
  }
  lay <- .page_layers_of(output, study)
  tokens <- .study_tokens(study)
  run <- function(f) {
    own <- .page_over(f(lay$template, "template"), f(lay$report, "report"))
    if (length(output$tokens)) own$tokens <- f(output$tokens, "report", map = TRUE)
    .page_resolve(f(lay$style, "style"), f(tokens, "study", map = TRUE), own)
  }
  val <- run(function(x, lab, map = FALSE) x)
  org <- run(function(x, lab, map = FALSE) .page_tag(x, lab, map = map))
  blk <- run(function(x, lab, map = FALSE) .page_tag(x, NA_character_, blocks = TRUE, map = map))
  rows <- list()
  walk <- function(v, o, b, path) {
    if (.is_map(v)) {
      for (k in names(v)) walk(v[[k]], o[[k]], b[[k]], c(path, k))
      return(invisible())
    }
    band <- path[1L] %in% .page_bands
    rows[[length(rows) + 1L]] <<- data.frame(
      key = path[1L], block = if (band) as.character(b) else NA_character_,
      line = if (band) as.integer(path[2L]) else NA_integer_,
      name = if (band) path[3L] %||% NA_character_ else paste(path[-1L], collapse = "."),
      value = .page_value_text(v), origin = as.character(o), stringsAsFactors = FALSE)
  }
  for (k in names(val)) walk(val[[k]], org[[k]], blk[[k]], k)
  if (!length(rows)) {
    return(data.frame(key = character(), block = character(), line = integer(), name = character(),
                      value = character(), origin = character(), stringsAsFactors = FALSE))
  }
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

# A page layer with each value replaced by `lab` (its maps, blocks and lines
# kept, its `~` and `!unset` as they are), so the same resolve that puts
# the values in place puts the labels there.  `blocks = TRUE`: a band's
# value is labelled by its block (`first`, `last`, the lines by number
# `body`).  `map = TRUE`: the layer is one map (the tokens).
.page_tag <- function(page, lab, blocks = FALSE, map = FALSE) {
  leaf <- function(v, l = lab) if (is.null(v) || inherits(v, "tfl_unset")) v else l
  tag_map <- function(x, l = lab) {
    if (!.is_map(x)) return(leaf(x, l))
    x[] <- lapply(x, tag_map, l = l)
    x
  }
  tag_lines <- function(x, l) {
    if (!is.list(x) || inherits(x, "tfl_unset")) return(leaf(x, l))
    x[] <- lapply(x, tag_map, l = l)
    x
  }
  tag_band <- function(x) {
    if (!is.list(x) || inherits(x, "tfl_unset")) return(leaf(x))
    nm <- names(x) %||% rep("", length(x))
    x[] <- lapply(seq_along(x), function(i) {
      is_blk <- nm[i] %in% .page_blocks
      l <- if (blocks) if (is_blk) nm[i] else "body" else lab
      if (is_blk) tag_lines(x[[i]], l) else tag_map(x[[i]], l)
    })
    x
  }
  if (is.null(page) || inherits(page, "tfl_unset") || !is.list(page)) return(page)
  if (map) return(tag_map(page))
  for (k in names(page)) {
    page[k] <- list(if (k %in% .page_bands) tag_band(page[[k]]) else tag_map(page[[k]]))
  }
  page
}

# A page value as text (a number, a word, a call)
.page_value_text <- function(v) {
  if (is.atomic(v) && !is.object(v)) return(paste(as.character(v), collapse = ", "))
  paste(deparse(v), collapse = " ")
}

# A style set's page as a resolved page: its blocks in order, with no
# report over it
.page_config_flat <- function(set) .page_resolve(set$page, NULL, NULL)

# The page the sheets' default rows hold: the study's `standard` page

# The study's page: the style `standard` of its one series (the study's
# copy, .report_fold_series()), folded, as the blocks; the page its setup's
# fonts and every `standard_*` report start from
.study_default_page <- function(study, series = NULL) {
  if (is.null(series)) {
    series <- .report_fold_series(study, fn = "the study's page (its `page_standard` style)",
                                  name_with = "the page is one series' `page_standard`: copy one series, or name it by a report's template (`<series>/<template>`)")
  }
  pg <- .style_def_page(.page_style_default, series, study$dir)
  if (is.null(pg)) {
    stop(sprintf(paste0("the study's series %s has no style `%s` (its copy: ",
                        "spec/series/%s/templates/%s.yml): the study's page is that style's."),
                 series, .page_style_default, series, .page_style_default), call. = FALSE)
  }
  pg
}
