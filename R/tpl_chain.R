# ---- a template definition and its `extends:` chain (plan 21, PR-3a) ------------
#
# A template definition is one file of a series, templates/<name>.yml.  It
# names itself (`name:`, its file's name) and may extend one other
# definition of the same series (`extends: <name>`): the series is closed,
# so a parent is looked for only next to the definition (never in another
# series folder).  It may extend several (`extends: [<name>, <name>]`,
# canon 12-07) when their chains set no step in common (data, analysis,
# content, page; a param in its `step:`; `figure_style` one item): the
# chain is then each parent's chain in the order written, then the
# definition (.tpl_chain_read()).  The chain is read leaf first, then
# folded root -> leaf with one merge rule by value type (.tpl_def_over()),
# so its result has the shape of one file: tfl_template_resolve(), tfl_arg_defs(template = ) and
# every other reader of a template read that.
#
#   scalars (label, figure ...)    the later replaces
#   params                         by name; one param's definition key by key
#                                  (`default: !unset` is a value, "not
#                                  given"); `params: {x: !unset}` removes x
#   derive, figure_style           by name; `!unset` removes the name
#   data, analysis, groups         rows by `id:`: the same id is rewritten key
#                                  by key (a row with `code:` replaces the row
#                                  whole), a new id is appended, `!unset {id: x}`
#                                  removes the row, `<key>: !unset` in a same-id
#                                  row removes that key of the row (.rows_over())
#   content                        the cards (.cards_over()): the creators first
#                                  (inst/spec/kinds.yml), one each, merged by
#                                  argument; the modifiers in chain order, one
#                                  with an `id:` replaced by a later one of that
#                                  id, `- <fn>: !unset` with `id: x` removing it
#   page                           a call's arguments by name, a band's lines by
#                                  number and a line's cells (.page_over())
#   other lists (check)            the later replaces whole
#   `<key>: !unset`                removes the key
#   `<key>: ~`                     is not written (canon 11-30): the value
#                                  above stays (a param, a param's key, a
#                                  row's key, a map's name, a card's argument
#                                  too); the page's own rule, .page_over()
#
# The result carries attributes: "chain" (the definitions' names, root
# first; with several parents, the order above), "file" (the leaf's file), "files" (each definition's file, root
# first), "from" (the definition each param, default, row and card came
# from), "untyped" (the params a definition adds with no `type:` and no
# definition above typing them; tfl_check_spec() stops on them),
# "kinds" (the report kinds the chain's kind-bound blocks and cards all
# apply to, inst/spec/kinds.yml; none when it has none), "kind_items"
# (those blocks and cards: definition, item, kinds) and "style" (the
# styles the chain folds on, .tpl_chain_style(); NA when none).

# The keys a template definition takes are .spec_keys' part "template" (a
# closed list; the old ones, .spec_keys_old's part "template", stop with
# their new form)

# The depth above which tfl_check_spec() notes a chain (the definitions,
# the report not counted)
.tpl_chain_note_depth <- 6L

# Is `x` an `!unset` as either reader gives it (the series reader's
# tfl_unset(), the argument reader's tagged value)?
.tpl_is_unset <- function(x) {
  inherits(x, "tfl_unset") || (inherits(x, "tfl_tagged") && identical(attr(x, "tag"), "unset"))
}

# The id an `!unset {id: x}` row names (NA: none)
.tpl_unset_id <- function(x) {
  id <- if (inherits(x, "tfl_tagged")) {
    v <- x$value
    if (is.list(v)) v[["id"]]
  } else attr(x, "id")
  id <- as.character(unlist(id))
  if (length(id) == 1L && !is.na(id) && nzchar(id)) id else NA_character_
}

# A map as read: a named list that is not a tagged value
.tpl_is_map <- function(x) is.list(x) && !is.object(x) && length(x) > 0L && .series_is_map(x)

# A template's definition: its chain read from the leaf's series folder and
# folded root -> leaf.  `template` is "<series>/<name>"; `study_dir` reads
# the study's copy (.template_file()); `tags` the reader: "series" (the
# series tags as markers, .series_handlers(): tfl_template_resolve()) or
# "arg" (each tag a tfl_tagged value, .arg_yaml_handlers(): tfl_arg_defs()).
.tpl_def <- function(template, study_dir = NULL, tags = c("series", "arg")) {
  tags <- match.arg(tags)
  template <- .tpl_name_in(template)
  leaf <- .template_file(template, study_dir)
  # (kept while the files of its folder are the same: every report of a
  # study resolves its template, the same chain read again and again; a
  # definition read with a warning or a message is not kept, so each read
  # says it)
  key <- .tpl_def_key(template, study_dir, tags, leaf)
  hit <- if (!is.null(key)) .tpl_def_memo[[key]]
  if (!is.null(hit)) return(hit)
  said <- FALSE
  out <- withCallingHandlers(.tpl_def_make(template, study_dir, tags, leaf),
                             warning = function(w) said <<- TRUE,
                             message = function(m) said <<- TRUE)
  if (!is.null(key) && !said) {
    if (length(.tpl_def_memo) > 500L) rm(list = ls(.tpl_def_memo, all.names = TRUE), envir = .tpl_def_memo)
    .tpl_def_memo[[key]] <- out
  }
  out
}
.tpl_def_memo <- new.env(hash = TRUE, parent = emptyenv())

# What a definition is read from: the template, the study, the reader, its
# file and every definition file of its folder (a chain extends only
# definitions of its own folder), by content.  NULL when a file cannot be
# read (no key: read each time).
.tpl_def_key <- function(template, study_dir, tags, leaf) {
  dir <- dirname(leaf)
  fs <- sort(list.files(dir, "[.]yml$", full.names = TRUE))
  md5 <- .file_md5(fs)
  if (!length(fs) || anyNA(md5)) return(NULL)
  paste(c(template, study_dir %||% "", tags, leaf, basename(fs), md5), collapse = "\r")
}

.tpl_def_make <- function(template, study_dir, tags, leaf) {
  handlers <- if (identical(tags, "arg")) .arg_yaml_handlers() else .series_handlers()
  parts <- .tpl_name_parts(template)
  lin <- if (length(parts) > 1L) {
    # (a report's several templates, canon 12-08: the chain of a definition
    # that extends them and writes nothing of its own)
    stem <- sub("^[^/]*/", "", template)
    .tpl_chain_read(stem, leaf, dirname(leaf), handlers, template, study_dir,
                    y = list(name = stem, extends = as.list(sub("^[^/]*/", "", parts))))
  } else {
    .tpl_chain_read(sub("[.]yml$", "", basename(leaf)), leaf, dirname(leaf), handlers,
                    template, study_dir)
  }
  defs <- lin$defs
  files <- lin$files
  chain <- lin$names
  # (every definition's page is folded, a layout's over the styles it
  # extends, P1; `from$page` says which definition set each page value,
  # P13, .page_from_over())
  is_style <- .tpl_style_flags(defs)
  out <- list()
  from <- list(params = character(), defaults = character(), data = character(),
               analysis = character(), groups = character(), content = character())
  untyped <- character()
  removed <- character()
  for (i in seq_along(defs)) {
    r <- .tpl_def_over(out, defs[[i]], chain[[i]], from)
    out <- r$def
    from <- r$from
    untyped <- c(setdiff(untyped, c(r$typed, r$removed)), r$untyped)
    removed <- c(removed, r$removed)
  }
  pf <- character()
  for (i in seq_along(defs)) {
    if (!is.null(defs[[i]][["page"]])) pf <- .page_from_over(pf, defs[[i]][["page"]], chain[[i]])
  }
  from$page <- pf
  out[["extends"]] <- NULL
  out$name <- chain[[length(chain)]]
  items <- .tpl_def_kind_items(out, defs, chain, from$content)
  kinds <- if (nrow(items)) Reduce(intersect, strsplit(items$kinds, "|", fixed = TRUE),
                                   .tpl_kinds_table()$kinds) else character()
  style <- .tpl_chain_style(defs, chain, is_style)
  # (`removed`: the params a definition of the chain takes away with
  # `!unset`, and no later one gives again; `content_layers`: each
  # definition's own cards, root first)
  structure(out, chain = chain, file = leaf, files = files, from = from, untyped = unique(untyped),
            kinds = kinds, kind_items = items, style = style,
            removed = setdiff(unique(removed), names(out[["params"]])),
            content_layers = lapply(defs, function(d) d[["content"]]), multi = lin$multi)
}

# The names a definition's `extends:` gives (`p` as read: one name, or a
# list of names, canon 12-07), in the order written; none for none
.tpl_extends_names <- function(p) {
  if (is.null(p)) return(character())
  if (is.list(p) && !is.object(p) && is.null(names(p)) &&
      all(vapply(p, function(e) is.character(e) && length(e) == 1L, NA))) {
    p <- unlist(p, use.names = FALSE)
  }
  p
}

# A definition's chain, read from its folder `dir` (`nm` its name, `f` its
# file): each parent's own chain in the order its `extends:` writes them,
# a definition two parents share once (where it first comes), then the
# definition.  `path`: the definitions being read, the leaf first (a name
# met again goes round).  list(defs, names, files), root first.
.tpl_chain_read <- function(nm, f, dir, handlers, template, study_dir, path = character(),
                            y = NULL) {
  if (nm %in% path) {
    stop(sprintf("template %s: extends: goes round: %s.", template,
                 paste(c(path, nm), collapse = " -> ")), call. = FALSE)
  }
  # (`y` given: a report's several templates, no file of its own)
  several <- !is.null(y)
  if (!several) {
    y <- .tpl_def_read(f, handlers)
    .tpl_def_check(y, nm, f, study_dir, template)
  }
  subs <- lapply(.tpl_extends_names(y[["extends"]]), function(p) {
    pf <- file.path(dir, paste0(p, ".yml"))
    .tpl_old_extends_check(p, dir, sprintf("template %s: %s extends %s", template, nm, p))
    # (the file by its exact name: on a file system that does not tell the
    # letter case, `Standard_letter` would find page_standard.yml)
    if (!file.exists(pf) || !paste0(p, ".yml") %in% list.files(dir)) {
      miscased <- list.files(dir)[tolower(list.files(dir)) == tolower(paste0(p, ".yml"))]
      stop(sprintf(paste0("template %s: %s extends %s, and there is no %s%s (a definition extends ",
                          "one of its own series, in the same folder)%s."),
                   template, nm, p, pf,
                   if (length(miscased)) sprintf(" (there is %s: write `extends: %s`)", miscased[[1L]],
                                                 sub("[.]yml$", "", miscased[[1L]])) else "",
                   if (!is.null(study_dir)) {
                     paste0("; ", .study_series_copy_hint(study_dir, sub("/.*$", "", template)))
                   } else ""), call. = FALSE)
    }
    c(.tpl_chain_read(p, pf, dir, handlers, template, study_dir, c(path, nm)), list(parent = p))
  })
  if (length(subs) > 1L) .tpl_extends_overlap_check(subs, nm, template, report = several)
  # (a definition that extends several: the parents that have processing,
  # for the check, SR1187; a report's several templates are 5-7-3's)
  multi <- unlist(lapply(subs, function(s) s$multi), recursive = FALSE)
  if (length(subs) > 1L && !several) {
    proc <- vapply(subs, function(s) !all(vapply(s$defs, .tpl_is_style_def, NA)), NA)
    multi <- c(multi, list(list(definition = nm, parents = vapply(subs, function(s) s$parent, ""),
                                processing = proc)))
  }
  defs <- list()
  names <- character()
  files <- character()
  for (s in subs) {
    new <- !s$names %in% names
    defs <- c(defs, s$defs[new])
    names <- c(names, s$names[new])
    files <- c(files, s$files[new])
  }
  list(defs = c(defs, list(y)), names = c(names, nm), files = c(files, f), multi = multi)
}

# The steps a definition as read (`y`) writes (canon 12-07): data,
# analysis, content and page by its blocks, a param in its own `step:`,
# `figure_style` one item of its own
.tpl_def_steps <- function(y) {
  out <- character()
  for (k in intersect(names(y), c(.arg_steps, "figure_style"))) {
    if (is.null(y[[k]]) || .tpl_is_unset(y[[k]])) next
    out <- c(out, k)
  }
  ps <- y[["params"]]
  if (is.list(ps) && !is.object(ps)) {
    for (p in ps) {
      st <- if (is.list(p) && !is.object(p)) p[["step"]]
      if (inherits(st, "tfl_tagged")) st <- st$value
      if (is.character(st) && length(st) == 1L && !is.na(st)) out <- c(out, st)
    }
  }
  unique(out)
}

# Several parents (`subs`, .tpl_chain_read()'s for each, with `parent`)
# of the definition `nm`: each parent's whole chain counted, no step in two
# of them (canon 12-07); stops naming the step and the two parents
.tpl_extends_overlap_check <- function(subs, nm, template, report = FALSE) {
  steps <- lapply(subs, function(s) unique(unlist(lapply(s$defs, .tpl_def_steps))))
  for (i in seq_along(subs)[-length(subs)]) {
    for (j in seq(i + 1L, length(subs))) {
      both <- intersect(steps[[i]], steps[[j]])
      if (length(both) && report) {
        stop(sprintf(paste0("template %s: the report names %s and %s, and both set the %s step (%s); ",
                            "a report names several templates only when their steps do not overlap."),
                     paste(.tpl_name_parts(template), collapse = ", "), subs[[i]]$parent,
                     subs[[j]]$parent, both[[1L]], paste(both, collapse = ", ")), call. = FALSE)
      }
      if (length(both)) {
        stop(sprintf(paste0("template %s: %s extends %s and %s, and both set the %s step (%s); ",
                            "a definition extends several only when their steps do not overlap."),
                     template, nm, subs[[i]]$parent, subs[[j]]$parent, both[[1L]],
                     paste(both, collapse = ", ")), call. = FALSE)
      }
    }
  }
  invisible()
}

# A figure style block as a style definition writes it (`figure_style:`,
# spec/defaults.yml's form: settings, colors, markers as lists of records;
# R/fig_style.R .fig_style_study()) as what differs from tflspec's own (NULL:
# none): the settings rows whose value differs (a row tflspec has no row of
# too), and the colors and markers tables whole when they differ (a palette
# is read by its name, a marker by its label: no row of them is filled in
# from tflspec's own, as a settings row is, R/fig_style.R .fs_fill()).
# style_figure holds tflspec's own, so a figure on it differs in none
# (plan 21.11).
.tpl_fig_style_diff <- function(fs) {
  if (!is.list(fs) || !length(fs)) return(NULL)
  .keep_pure("fig_style_diff", fs, function() .tpl_fig_style_diff_now(fs))
}
.tpl_fig_style_diff_now <- function(fs) {
  b <- .fig_style_builtin()
  s <- .fig_style_study(fs)
  d <- list()
  for (k in names(s)) {
    if (!identical(k, "settings")) {
      if (!isTRUE(all.equal(s[[k]], b[[k]], check.attributes = FALSE))) d[[k]] <- s[[k]]
      next
    }
    at <- match(paste(s$settings$type, s$settings$key), paste(b$settings$type, b$settings$key))
    same <- !is.na(at) & mapply(identical, s$settings$value, b$settings$value[at])
    if (!all(same)) d$settings <- `rownames<-`(s$settings[!same, , drop = FALSE], NULL)
  }
  if (length(d)) d
}

# The keys a style definition holds (plan 12.2, canon 12-07: page_standard, style_table,
# page_small ...): a page, its cards (a study's copy of style_table
# holds the study's, plan 23 P4), a figure's style, its name and the one
# it extends -- no params, data or analysis rows (a layout's)
.tpl_style_keys <- c("name", "label", "extends", "page", "content", "figure_style")

# Does a definition as read (`y`) hold a style's keys only?
.tpl_is_style_def <- function(y) is.list(y) && all(names(y) %in% .tpl_style_keys)

# Which definitions of a chain (`defs`, root first) are styles: it and every
# definition it extends hold a style's keys only, and one of them a page,
# a figure's style or cards (page_standard, a page, is one;
# style_table, cards only, a parent of several `extends:`, canon
# 12-07, is one; a definition with its name only is none,
# and so is a child with a page only of a layout)
# The styles a chain folds on (`defs` and `chain` root first, `is_style`
# .tpl_style_flags()): its style definitions no other one of them extends,
# joined by "+" in the chain's order -- one name for a chain of styles each
# extending the one before (the last), the page and the look of a layout
# on two (`page_standard+style_table`, a name .tpl_def() reads
# as the two, canon 12-08); NA when the chain has none
.tpl_chain_style <- function(defs, chain, is_style) {
  at <- which(is_style)
  if (!length(at)) return(NA_character_)
  ext <- unlist(lapply(defs[at], function(y) sub("^[^/]*/", "", .tpl_extends_names(y[["extends"]]))),
                use.names = FALSE)
  tips <- setdiff(chain[at], ext)
  if (!length(tips)) tips <- chain[[max(at)]]
  paste(tips, collapse = "+")
}

.tpl_style_flags <- function(defs) {
  keys <- vapply(defs, .tpl_is_style_def, NA)
  look <- vapply(defs, function(y) any(c("page", "figure_style", "content") %in% names(y)), NA)
  cumsum(!keys) == 0L & cumsum(look) > 0L
}

# One definition file as read (an empty file: an empty map)
.tpl_def_read <- function(f, handlers) {
  y <- .yaml_read_spec(f, handlers = handlers)
  if (is.null(y)) y <- list()
  if (!is.list(y) || (length(y) && !.series_is_map(y))) {
    stop(f, ": a template definition is a map of its keys.", call. = FALSE)
  }
  # (its `analysis:` the list of its rows, as a report's: the map of only
  # `analyses:` an old form, spec SR0120 -- read, its rows were lost)
  an <- y[["analysis"]]
  if (.is_map(an) && identical(names(an), "analyses")) {
    .old_form_stop("analysis_map", f, was = "a template's `analysis:` written as the map `{analyses: [...]}`",
                   instead = "write `analysis:` as the list of the template's analysis rows")
  }
  .rows_id_check(y, f)
  y
}

# Two rows of one definition (a template file, a report) with one `id:` in
# `data:`, `analysis:` or `groups:` would merge silently: stop at read,
# naming the file.  (A `!unset {id: x}` row removes a row of a layer below,
# it is no row of this one.)
.rows_id_check <- function(y, file) {
  for (sec in c("data", "analysis", "groups")) {
    rows <- y[[sec]]
    if (!is.list(rows) || is.object(rows) || !is.null(names(rows))) next
    ids <- vapply(rows, function(r) {
      id <- if (is.list(r) && !is.object(r)) r[["id"]]
      if (is.character(id) && length(id) == 1L && !is.na(id)) id else NA_character_
    }, "")
    dup <- unique(ids[!is.na(ids) & duplicated(ids)])
    if (length(dup)) {
      stop(sprintf("%s: two %s rows have id `%s` (an id names one row).", file, sec, dup[1L]),
           call. = FALSE)
    }
  }
  invisible(y)
}

# One definition's own form: its keys a closed list (an old key stops with
# its new form, R/spec_old_forms.R), `name:` its file's name, `extends:` one
# name of a definition of its series, or a list of such names (canon 12-07)
.tpl_def_check <- function(y, stem, file, study_dir = NULL, template = NULL) {
  if (!is.null(study_dir) && !is.null(template)) {
    # (a study's copy made before this tflspec holds the old keys: copy again)
    tryCatch(.spec_keys_raise(.spec_keys_find(y, "template", file)),
             tflspec_spec_keys = function(e) {
               if (any(!is.na(e$problems$form))) {
                 e$message <- paste0(conditionMessage(e), "
",
                                     .study_series_copy_hint(study_dir, sub("/.*$", "", template), stem), ".")
               }
               stop(e)
             })
  } else {
    .spec_keys_raise(.spec_keys_find(y, "template", file))
  }
  .spec_keys_raise(.page_key_problems(y[["page"]], file))
  nm <- y[["name"]]
  if (!is.character(nm) || length(nm) != 1L || is.na(nm) || !identical(nm, stem)) {
    if (is.null(nm) && !is.null(study_dir) && !is.null(template)) {
      # (a study's copy made before this tflspec has no `name:`: copy again)
      stop(sprintf("%s: a template definition names itself (`name: %s`, its file's name), and this copy does not: %s.",
                   file, stem, .study_series_copy_hint(study_dir, sub("/.*$", "", template), stem)),
           call. = FALSE)
    }
    stop(sprintf("%s: a template definition names itself: write `name: %s` (its file's name)%s.",
                 file, stem,
                 if (is.character(nm) && length(nm) == 1L) sprintf(", not `name: %s`", nm) else ""),
         call. = FALSE)
  }
  p <- y[["extends"]]
  if (!is.null(p)) p <- .tpl_extends_names(p)
  if (!is.null(p) && (!is.character(p) || !length(p) || anyNA(p) || is.object(p) ||
                      !all(grepl("^[A-Za-z][A-Za-z0-9_]*$", p)) || anyDuplicated(p))) {
    shown <- if (is.character(p) && length(p) == 1L) p else
      tryCatch(paste(deparse(unclass(p)), collapse = " "), error = function(e) "?")
    stop(sprintf(paste0("%s: `extends:` names the definition it extends, of the same series ",
                        "(`extends: page_standard`), or a list of them whose steps do not overlap ",
                        "(`extends: [page_standard, style_table]`), not %s."), file, shown),
         call. = FALSE)
  }
  invisible()
}

# A definition (`over`, named `nm`) over the fold so far (`base`); `from`
# says where each param, default, row and card came from.  A key written
# `~` is not written (canon 11-30): the value above stays; `!unset` removes
# it.  list(def, from, untyped: the params `over` adds with no `type:`,
# typed: the names `over` types, removed: the names it removes)
.tpl_def_over <- function(base, over, nm, from) {
  untyped <- character()
  typed <- character()
  removed <- character()
  for (k in names(over)) {
    v <- over[[k]]
    if (is.null(v)) next
    if (.tpl_is_unset(v)) {
      if (k == "params") {
        removed <- names(base[["params"]])
        from$defaults <- character()
      }
      base[[k]] <- NULL
      if (k %in% names(from)) from[[k]] <- character()
      next
    }
    if (k == "params") {
      r <- .tpl_params_over(base$params, v, nm, from$params, from$defaults)
      base["params"] <- list(r$params)
      from$params <- r$from
      from$defaults <- r$defaults
      untyped <- r$untyped
      typed <- r$typed
      removed <- r$removed
    } else if (k %in% c("data", "analysis", "groups")) {
      r <- .rows_over(base[[k]], v, nm, from[[k]], where = paste0(nm, ": ", k))
      base[k] <- list(r$rows)
      from[[k]] <- r$from
    } else if (k == "content") {
      r <- .cards_over(base$content, v, nm, from$content)
      base["content"] <- list(r$cards)
      from$content <- r$from
    } else if (k == "page") {
      base["page"] <- list(.page_over(base$page %||% list(), v))
    } else if (k %in% c("derive", "figure_style")) {
      base[k] <- list(.tpl_map_over(base[[k]], v))
    } else {
      base[k] <- list(v)
    }
  }
  list(def = base, from = from, untyped = untyped, typed = typed, removed = removed)
}

# A map over a map by name: a name's value replaced whole, `!unset` removes
# the name, `~` keeps it, a new name appended (a value that is not a map
# replaces whole; `~` keeps the map above)
.tpl_map_over <- function(base, over) {
  if (is.null(over)) return(base)
  if (!.tpl_is_map(over)) return(over)
  out <- if (.tpl_is_map(base)) base else list()
  for (k in names(over)) {
    v <- over[[k]]
    if (is.null(v)) next
    if (.tpl_is_unset(v)) out[[k]] <- NULL else out[k] <- list(v)
  }
  out
}

# The params over the params above: by name, a definition key by key (`~`,
# a param or a key, not written).  A new name with only `default:` has no
# type (`untyped`), and so has one with other keys and no `type:` (spec
# 5-11-15); `removed`, the names `!unset` removes.
.tpl_params_over <- function(base, over, nm, from, defaults) {
  if (!is.list(over) || (length(over) && !.series_is_map(over))) {
    stop(sprintf("template %s: params: is a map of argument definitions.", nm), call. = FALSE)
  }
  out <- if (.tpl_is_map(base)) base else list()
  untyped <- character()
  typed <- character()
  removed <- character()
  for (p in names(over)) {
    d <- over[[p]]
    if (is.null(d)) next
    if (.tpl_is_unset(d)) {
      out[[p]] <- NULL
      from <- from[names(from) != p]
      defaults <- defaults[names(defaults) != p]
      removed <- c(removed, p)
      next
    }
    if (!is.list(d) || is.object(d) || (length(d) && !.series_is_map(d))) {
      stop(sprintf("template %s: params: %s is a map of its definition's keys (type:, default: ...).",
                   nm, p), call. = FALSE)
    }
    d <- d[!vapply(d, is.null, NA)]
    if (p %in% names(out) && is.list(out[[p]])) {
      if (!length(d)) next
      # (a default over the parent's sample value: the sample goes)
      if (!is.null(d[["default"]]) && !.tpl_is_unset(d[["default"]])) out[[p]]$sample <- NULL
      for (key in names(d)) out[[p]][key] <- list(d[[key]])
      # (these keys of the parent's taken away)
      for (key in c("sample", "instead_of", "only_with")) {
        if (.tpl_is_unset(d[[key]])) out[[p]][[key]] <- NULL
      }
    } else {
      out[p] <- list(d)
      if (!"type" %in% names(d)) untyped <- c(untyped, p)
    }
    if ("type" %in% names(d)) typed <- c(typed, p)
    from[[p]] <- nm
    if ("default" %in% names(d)) defaults[[p]] <- nm
  }
  # (a param removed is no longer one the others take the place of or need)
  for (p in names(out)) for (key in c("instead_of", "only_with")) {
    if (any(unlist(out[[p]][[key]]) %in% removed)) {
      out[[p]][[key]] <- setdiff(unlist(out[[p]][[key]]), removed)
      if (!length(out[[p]][[key]])) out[[p]][[key]] <- NULL
    }
  }
  list(params = out, from = from, defaults = defaults, untyped = untyped, typed = typed,
       removed = removed)
}

# Rows by `id:` (a template's data and analysis rows over its parent's, a
# report's data rows over its template's): a row of an id already there is
# rewritten key by key -- a row with `code:` (not `!unset`) replaces it
# whole; `where:` and `then:` are added to the key above (.row_both(), SR1379,
# SR1380) --, a key written `~` keeps the one above, a new id is appended,
# `!unset {id: x}` removes the row of id x (one there must be), a key written
# `!unset` in a same-id row removes that key (in a new row it is dropped).  A list that
# is not rows (a figure's data map, the steps form) replaces whole.  `nm`,
# the definition (or "report") the rows come from, recorded in `from` by
# id.  `rename`: a report's data rows (spec 1-10-17-3): a row of an id
# already there with `new_id:` is renamed in place (.data_row_rename()).
# `needs`: the keys a row cannot do without, which `!unset` does not take away
# unless the row gives its own `method:` or `code:` (.row_need_stop()).
# list(rows, from, renamed: the old ids by their new ids)
.rows_over <- function(base, over, nm = "report", from = character(), where = nm, rename = FALSE,
                       needs = character()) {
  is_rows <- function(x) is.null(x) || (is.list(x) && !is.object(x) && is.null(names(x)))
  if (!is_rows(base) || !is_rows(over)) return(list(rows = over, from = character()))
  rows <- base %||% list()
  ids <- function() vapply(rows, function(e) {
    id <- if (is.list(e) && !is.object(e)) e[["id"]]
    as.character(unlist(id) %||% NA_character_)[1L]
  }, "")
  renamed <- character()
  over_ids <- vapply(over %||% list(), function(e) {
    if (is.list(e) && !is.object(e)) as.character(unlist(e[["id"]]) %||% NA_character_)[1L] else NA_character_
  }, "")
  for (r in over %||% list()) {
    if (is.null(r)) next
    nid <- if (is.list(r) && !is.object(r)) r[["new_id"]]
    if (!is.null(nid)) {
      if (!rename) {
        stop(sprintf("%s: `new_id:` renames a template's data row in a report; it is not a key of this list.", where),
             call. = FALSE)
      }
      r[["new_id"]] <- NULL
    }
    if (.tpl_is_unset(r)) {
      id <- .tpl_unset_id(r)
      k <- if (!is.na(id)) match(id, ids()) else NA_integer_
      if (is.na(k)) {
        stop(sprintf("%s: `!unset {id: %s}` names no row above it (the ids: %s).", where,
                     if (is.na(id)) "?" else id, paste(stats::na.omit(ids()), collapse = ", ")),
             call. = FALSE)
      }
      rows <- rows[-k]
      from <- from[names(from) != id]
      next
    }
    id <- if (is.list(r) && !is.object(r)) as.character(unlist(r[["id"]]) %||% NA_character_)[1L] else NA_character_
    k <- if (is.na(id)) NA_integer_ else match(id, ids())
    if (!is.null(nid)) {
      new <- .data_row_rename_id(nid, id, k, ids(), over_ids, where)
      if (!identical(new, id)) renamed[[new]] <- id
    }
    if (is.na(k)) {
      if (is.list(r) && !is.object(r)) {
        off <- vapply(r, .tpl_is_unset, logical(1))
        # (a row that only takes keys away has a row above it to take them from)
        if (any(off) && !length(setdiff(names(r)[!off], c("id", "label")))) {
          stop(sprintf("%s: row %s takes away `%s`, and there is no row of this id above it (the ids: %s).",
                       where, id, paste(names(r)[off], collapse = "`, `"),
                       paste(stats::na.omit(ids()), collapse = ", ")), call. = FALSE)
        }
        r <- r[!off]
      }
      if (is.list(r) && is.character(r[["then"]])) attr(r[["then"]], "tfl_owner") <- nm
      rows <- c(rows, list(r))
    } else if (!is.null(r[["code"]]) && !.tpl_is_unset(r[["code"]])) {
      rows[[k]] <- r
    } else {
      for (key in names(r)) {
        if (is.null(r[[key]])) next
        if (.tpl_is_unset(r[[key]])) {
          if (key %in% needs && !is.null(rows[[k]][[key]]) &&
              !any(vapply(r[intersect(c("method", "code"), names(r))], Negate(.tpl_is_unset), NA))) {
            .row_need_stop(where, id, key)
          }
          rows[[k]][key] <- NULL
        } else if (key %in% .row_both_keys && is.null(r[["code"]]) && !is.null(rows[[k]][[key]]) &&
                   !.tpl_is_unset(rows[[k]][[key]])) {
          # (both keys hold: the row above's and this one's; see .row_both())
          rows[[k]][key] <- list(.row_both(key, rows[[k]][[key]], r[[key]], nm, id,
                                           if (id %in% names(from)) from[[id]], where))
        } else {
          v <- r[[key]]
          if (identical(key, "then") && is.character(v)) attr(v, "tfl_owner") <- nm
          rows[[k]][key] <- list(v)
        }
      }
    }
    if (!is.null(nid) && !identical(new, id)) {
      rows[[k]] <- .data_row_rename(rows[[k]], new)
      from <- from[names(from) != id]
      id <- new
    }
    if (!is.na(id)) from[[id]] <- nm
  }
  list(rows = rows, from = from, renamed = renamed)
}

# `!unset` on a key the row needs: said, with the row and the key (without it
# the program would read no data, or the table have no rows)
.row_need_stop <- function(where, id, key) {
  stop(sprintf(paste0("%s: `%s: !unset` in row %s takes away the `%s` of the template's row, which cannot do ",
                      "without it. Give another value, or leave the key out for the template's."),
               where, key, id, key), call. = FALSE)
}

# ---- a report renames a template's data row (spec 1-10-17-3, SR1361) -------
# `{id: adsl_sub, new_id: my_adsl}`: the row of that id is merged as any row
# (the other keys of the entry apply), then its `id` is the new one, at its
# place.  What the TEMPLATE wrote that names the row follows it
# (.tpl_follow_rename(): whole values, and the symbols of its R code); a
# reference the REPORT wrote with the old id is a check error
# (.tpl_dangling_rows()).  What is not written follows too, a records row's
# blank `subjects_in` (.data_rows_subjects_follow()).

# The new id, or a stop: it must be a valid id, the entry must name a row of
# the template (`k`), and no other row (the template's, or one the report
# writes) has it
.data_row_rename_id <- function(nid, id, k, ids, over_ids, where) {
  new <- if (is.character(nid) && length(nid) == 1L && !is.na(nid)) trimws(nid) else NA_character_
  if (is.na(new) || !.adata_name_ok(new)) {
    stop(sprintf(paste0("%s: `new_id: %s` is not an id: R's name, a lower-case letter first, then ",
                        "lower-case letters, digits, _ or ."),
                 where, paste(as.character(unlist(nid)), collapse = ", ")), call. = FALSE)
  }
  if (is.na(id) || is.na(k)) {
    stop(sprintf("%s: `new_id: %s` is on %s, which is no row of the template (the ids: %s); `new_id:` renames one.",
                 where, new, if (is.na(id)) "an entry with no `id:`" else paste0("`id: ", id, "`"),
                 paste(stats::na.omit(ids), collapse = ", ")), call. = FALSE)
  }
  if (!identical(new, id) && (new %in% ids || new %in% over_ids)) {
    stop(sprintf("%s: `new_id: %s` (of `%s`) is the id of another data row; give it a name no row has.",
                 where, new, id), call. = FALSE)
  }
  new
}

# The renames a report's data rows write, old id by new id (the entry's own
# `id` and `new_id`; what is not a name is left to .data_row_rename_id())
.data_rows_renames <- function(data) {
  if (!is.list(data) || !is.null(names(data))) return(character())
  one <- function(e) {
    if (!is.list(e) || inherits(e, "tfl_unset")) return(NULL)
    id <- e[["id"]]
    nid <- e[["new_id"]]
    if (is.character(id) && is.character(nid) && length(id) == 1L && length(nid) == 1L &&
        !is.na(id) && !is.na(nid) && !identical(trimws(nid), id)) stats::setNames(trimws(nid), id)
  }
  unlist(lapply(data, one))
}

# What the TEMPLATE wrote that names a renamed row reads the new id (`renames`:
# old id by new id): a value that is the id, anywhere in `x` but the keys that
# name or describe a thing.  The report's own references are not touched
# (they stay check errors).  The template's R code (`!r`, or a derived value) names the row as an
# object: .r_symbols_renamed().
.tpl_follow_rename <- function(x, renames) {
  if (!length(renames) || is.null(x) || inherits(x, "tfl_unset")) return(x)
  if (inherits(x, "tfl_r")) {
    for (i in seq_along(x)) x[i] <- .r_symbols_renamed(as.character(unclass(x))[i], renames)
    return(x)
  }
  if (is.list(x)) {
    skip <- c("id", "label", "note", "description", "help", "title", "name", "params")
    for (k in seq_along(x)) {
      if (!is.null(names(x)) && names(x)[k] %in% skip) next
      x[k] <- list(.tpl_follow_rename(x[[k]], renames))
    }
    return(x)
  }
  if (is.character(x) && !is.object(x)) {
    hit <- !is.na(x) & x %in% names(renames)
    x[hit] <- unname(renames[x[hit]])
    # (a text of R: a derived value, `!r` aside; a text that does not parse stays)
    for (i in which(!hit)) x[i] <- .r_symbols_renamed(x[i], renames)
  }
  x
}

# R code with the names of renamed objects (`renames`: old by new) replaced:
# the parser's SYMBOL tokens only, each at its place, so the layout, strings
# and comments stay as written.  Not a name after `$` or `@`, not an
# argument's name (SYMBOL_SUB), not a call's (SYMBOL_FUNCTION_CALL).  Code
# that does not parse is left as it is (the check reports it).  The limit: a
# column named exactly like the data row, in a pipe, is the object to the
# parser and is renamed with it.
.r_symbols_renamed <- function(text, renames) {
  if (is.na(text) || !any(vapply(names(renames), grepl, NA, x = text, fixed = TRUE))) return(text)
  pd <- tryCatch(utils::getParseData(parse(text = text, keep.source = TRUE)), error = function(e) NULL)
  if (is.null(pd)) return(text)
  pd <- pd[pd$terminal, , drop = FALSE]
  pd <- pd[order(pd$line1, pd$col1), , drop = FALSE]
  after_dollar <- c(FALSE, pd$token[-nrow(pd)] %in% c("'$'", "'@'"))
  hit <- which(pd$token == "SYMBOL" & pd$text %in% names(renames) & !after_dollar)
  if (!length(hit)) return(text)
  lines <- strsplit(text, "\n", fixed = TRUE)[[1L]]
  for (k in rev(hit)) {
    l <- pd$line1[k]
    # (the parser's columns count a tab up to the next 8: the character there)
    cols <- Reduce(function(n, ch) if (ch == "\t") (n %/% 8L + 1L) * 8L else n + 1L,
                   strsplit(lines[l], "")[[1L]], accumulate = TRUE, 0L)[-1L]
    at <- match(pd$col1[k], cols)
    lines[l] <- paste0(substr(lines[l], 1L, at - 1L), renames[[pd$text[k]]],
                       substr(lines[l], at + nchar(pd$text[k]), nchar(lines[l])))
  }
  paste(lines, collapse = "\n")
}

.data_row_rename <- function(row, new) {
  row[["id"]] <- new
  row
}

# After the rows are filled: a records row with no `subjects_in` keeps the
# subjects of the subject-level row `adsl_sub` (.adata_subjects_in_default(),
# SR0237); once that row is renamed (`renamed`: old ids by new ids), the
# default is the row at its new id.  The same rows as the default takes
.data_rows_subjects_follow <- function(rows, renamed) {
  sid <- "adsl_sub"   # (as .adata_subjects_in_default() reads it)
  new <- names(renamed)[renamed %in% sid]
  if (length(new) != 1L || !length(rows) || !is.null(names(rows))) return(rows)
  blank <- function(v) is.null(v) || inherits(v, "tfl_unset") || !length(v) ||
    all(is.na(v) | !nzchar(trimws(as.character(unlist(v)))))
  ids <- vapply(rows, function(e) as.character(unlist(e[["id"]]) %||% NA_character_)[1L], "")
  for (i in seq_along(rows)) {
    e <- rows[[i]]
    if (!is.list(e) || is.na(ids[i]) || ids[i] == new) next
    from <- as.character(unlist(e[["from"]]) %||% NA_character_)[1L]
    if (is.na(from) || !blank(e[["subjects_in"]]) || !blank(e[["population"]]) || !blank(e[["code"]]) ||
        toupper(from) %in% .subject_data() || !new %in% ids[seq_len(i - 1L)] || from %in% ids[seq_len(i - 1L)]) next
    rows[[i]][["subjects_in"]] <- new
  }
  rows
}

# The cards over the cards above (plan 12.3): the creator cards
# (inst/spec/kinds.yml `creators:`) first, in that order, one each, a later
# definition's merged into the one above by argument (`<arg>: !unset`
# removes it); a creator takes no `id:` and no `!unset`.  The modifier cards
# follow in chain order: one with an `id:` an earlier one has replaces it
# there, `- <fn>: !unset` with `id: x` removes the card of id x (one there
# must be, of the same function); any other is appended.  One `id:` names one
# card of a definition.  A function is known by its name (`pkg::` aside).  A
# list that is not cards (`!r`) replaces whole.  `from`: the definition each
# card came from.  list(cards, from)
.cards_over <- function(base, over, nm, from = character()) {
  if (!is.list(over) || is.object(over) || !is.null(names(over))) {
    return(list(cards = over, from = rep(nm, length(over))))
  }
  base <- if (is.list(base) && !is.object(base) && is.null(names(base))) base else list()
  from <- rep_len(as.character(from), length(base))
  creators <- .tpl_creators()
  fn_of <- function(cards) vapply(cards, function(card) .schema_fn_name(.tpl_card_fn(card)), "")
  own <- .tpl_card_ids(over)
  dup <- unique(own[!is.na(own) & duplicated(own)])
  if (length(dup)) {
    stop(sprintf("template %s: content: two cards have id %s; an `id:` names one card of a definition.",
                 nm, dup[1L]), call. = FALSE)
  }
  for (card in over) {
    if (is.null(card)) next
    fn <- .tpl_card_fn(card)
    fn0 <- .schema_fn_name(fn)
    id <- .tpl_card_ids(list(card))
    where <- sprintf("template %s: content: %s", nm, if (is.na(fn)) "a card" else fn)
    if (!is.na(fn) && fn0 %in% creators) {
      if (!is.na(id) || .tpl_is_unset(card[[fn]])) {
        stop(where, ": a creator card (", paste(creators, collapse = ", "), ") has no `id:` and no ",
             "`!unset`; a definition below changes only its arguments.", call. = FALSE)
      }
      k <- match(fn0, fn_of(base))
      if (is.na(k)) {
        base <- c(base, list(card))
        from <- c(from, nm)
      } else {
        base[[k]] <- .tpl_card_args_over(base[[k]], card, fn)
        from[k] <- nm
      }
      next
    }
    k <- if (is.na(id)) NA_integer_ else match(id, .tpl_card_ids(base))
    if (!is.na(fn) && .tpl_is_unset(card[[fn]])) {
      if (is.na(k)) {
        stop(sprintf("%s: `- %s: !unset` removes the card of its `id:`, %s.", where, fn,
                     if (is.na(id)) "and it has none" else
                       sprintf("and no card above has id %s (the ids: %s)", id,
                               paste(stats::na.omit(.tpl_card_ids(base)), collapse = ", "))),
             call. = FALSE)
      }
      fk <- fn_of(base)[[k]]
      if (!identical(fk, fn0)) {
        stop(sprintf("%s: `- %s: !unset` names id %s, and the card of that id above is a %s; write `- %s: !unset`.",
                     where, fn, id, fk, fk), call. = FALSE)
      }
      base <- base[-k]
      from <- from[-k]
    } else if (is.na(k)) {
      base <- c(base, list(card))
      from <- c(from, nm)
    } else {
      base[[k]] <- card
      from[k] <- nm
    }
  }
  # (the creators first, in the table's order; the modifiers as they came)
  cr <- match(fn_of(base), creators)
  o <- order(is.na(cr), cr, seq_along(base))
  list(cards = base[o], from = from[o])
}

# The cards' `id:`s (NA: none)
.tpl_card_ids <- function(cards) {
  vapply(cards, function(card) {
    id <- if (is.list(card) && !is.object(card) && !is.null(names(card))) card[["id"]]
    id <- as.character(unlist(id))
    if (length(id) == 1L && !is.na(id) && nzchar(id)) id else NA_character_
  }, "")
}

# A creator card's arguments over the one above, by name (`<arg>: !unset`
# removes the argument, `~` keeps it); arguments that are not a map replace
# whole.  Its other keys (`when:`) the later one's, where it gives them.  The
# card is written as the later one writes its function (`pkg::` or not).
.tpl_card_args_over <- function(base, over, fn) {
  fb <- .tpl_card_fn(base)
  b <- base[[fb]]
  v <- over[[fn]]
  maplike <- function(x) is.null(x) || identical(x, list()) || .tpl_is_map(x)
  args <- if (is.null(v)) b else if (maplike(b) && maplike(v)) .tpl_map_over(b %||% list(), v) else v
  names(base)[names(base) == fb] <- fn
  base[fn] <- list(args)
  for (k in setdiff(names(over), fn)) if (!is.null(over[[k]])) base[k] <- list(over[[k]])
  base
}

# ---- the kinds a template applies to (inst/spec/kinds.yml) -----------------------

.tpl_kinds_cache <- new.env(parent = emptyenv())

# The kinds table as read: kinds, creators, blocks, cards
.tpl_kinds_table <- function() {
  if (is.null(.tpl_kinds_cache$table)) {
    y <- .yaml_read(system.file("spec", "kinds.yml", package = "tflspec"))
    y$kinds <- as.character(unlist(y$kinds))
    for (k in c("creators", "blocks", "cards")) {
      y[[k]] <- lapply(y[[k]], function(v) as.character(unlist(v)))
    }
    .tpl_kinds_cache$table <- y
  }
  .tpl_kinds_cache$table
}

# The creator cards' functions, in their order
.tpl_creators <- function() unique(unlist(.tpl_kinds_table()$creators, use.names = FALSE))

# A card's function (NA: not a card of one function, `!r`)
.tpl_card_fn <- function(card) {
  if (!is.list(card) || is.object(card) || is.null(names(card))) return(NA_character_)
  fn <- setdiff(names(card), .card_reserved)
  if (length(fn) == 1L && nzchar(fn)) fn else NA_character_
}

# The kinds a card's function is bound to (none: it binds none): those whose
# creators or cards name it, else a figure for a figure function of the
# schema (schema.yml marks it `figure:`)
.tpl_card_kinds <- function(fn) {
  t <- .tpl_kinds_table()
  fn <- .schema_fn_name(fn)
  out <- t$kinds[vapply(t$kinds, function(k) fn %in% c(t$creators[[k]], t$cards[[k]]), NA)]
  if (!length(out)) {
    ent <- tryCatch(.schema_all(figure = FALSE)[[fn]], error = function(e) NULL)
    if (is.list(ent) && !is.null(ent$figure)) out <- "figure"
  }
  out
}

# Kind-bound items as rows: definition, item, kinds ("table|listing")
.tpl_kind_rows <- function(definition = character(), item = character(), kinds = character()) {
  data.frame(definition = definition, item = item, kinds = kinds, stringsAsFactors = FALSE)
}

# A folded definition's (`out`; `defs`, `chain` its definitions as read,
# root first) kind-bound blocks and cards, each with the definition it came
# from: a block, the nearest that writes it; a card, `from` (its fold's
# `from$content`).  A card a later definition removes binds none.  In chain
# order, a definition's blocks before its cards.
.tpl_def_kind_items <- function(out, defs, chain, from) {
  t <- .tpl_kinds_table()
  def <- character()
  item <- character()
  kinds <- character()
  for (b in names(t$blocks)) {
    if (is.null(out[[b]]) || .tpl_is_unset(out[[b]])) next
    held <- vapply(defs, function(y) !is.null(y[[b]]) && !.tpl_is_unset(y[[b]]), NA)
    def <- c(def, chain[[if (any(held)) max(which(held)) else length(chain)]])
    item <- c(item, paste0(b, ":"))
    kinds <- c(kinds, paste(t$blocks[[b]], collapse = "|"))
  }
  nb <- length(def)
  cards <- out[["content"]]
  if (is.list(cards) && !is.object(cards) && is.null(names(cards))) {
    for (i in seq_along(cards)) {
      fn <- .tpl_card_fn(cards[[i]])
      if (is.na(fn)) next
      k <- .tpl_card_kinds(fn)
      if (!length(k)) next
      def <- c(def, if (i <= length(from)) from[[i]] else chain[[length(chain)]])
      item <- c(item, paste0("content: ", fn))
      kinds <- c(kinds, paste(k, collapse = "|"))
    }
  }
  o <- order(match(def, chain), seq_along(def) > nb, seq_along(def))
  .tpl_kind_rows(def[o], item[o], kinds[o])
}

# One definition's (`y`, named `nm`, as read) kind-bound blocks and cards (a
# card that removes one binds none)
.tpl_kind_items <- function(y, nm) {
  t <- .tpl_kinds_table()
  item <- character()
  kinds <- character()
  for (b in names(t$blocks)) {
    if (!is.null(y[[b]]) && !.tpl_is_unset(y[[b]])) {
      item <- c(item, paste0(b, ":"))
      kinds <- c(kinds, paste(t$blocks[[b]], collapse = "|"))
    }
  }
  cards <- y[["content"]]
  if (is.list(cards) && !is.object(cards) && is.null(names(cards))) {
    for (card in cards) {
      fn <- .tpl_card_fn(card)
      if (is.na(fn) || .tpl_is_unset(card[[fn]])) next
      k <- .tpl_card_kinds(fn)
      if (length(k)) {
        item <- c(item, paste0("content: ", fn))
        kinds <- c(kinds, paste(k, collapse = "|"))
      }
    }
  }
  .tpl_kind_rows(rep(nm, length(item)), item, kinds)
}

# A definition's report kind when the report says none: its one kind, else a
# table (no kind-bound content, or several kinds)
.tpl_kind_of <- function(def) {
  k <- attr(def, "kinds")
  if (length(k) == 1L) k else "table"
}

# ---- tfl_check_spec(): the chain's own rows --------------------------------------

# The rows of a report's template definition (`o` a report as read, `id`
# its id; `study` the study spec): a param a definition adds with no
# `type:` that no definition types (an error, spec 5-11-15); a report kind its
# template's kinds exclude, or kind-bound content of no kind in common (an
# error naming the definition and the block or card); a card's
# `analysis_id` or an analysis row's `data:` naming no row of the merged
# template (an error, .tpl_dangling_rows()); an argument whose `ard_arg:`
# an analysis row holds at another value (a warning, .tpl_ard_arg_rows(),
# spec 1-8-3-4); a chain of more than
# .tpl_chain_note_depth definitions (a note).  None for a report on no series
# template, or one whose definition cannot be read (its resolve says why).
# `outs`: the study's reports by id, or NULL (a figure's ARD source report
# is then read from the study's folder).
.tpl_chain_check_rows <- function(o, study, id, outs = NULL) {
  ts <- tryCatch(.tpl_spec_of(o), error = function(e) NULL)
  if (is.null(ts) || !grepl("/", ts$name, fixed = TRUE)) return(.check_rows())
  def <- tryCatch(.tpl_def(ts$name, study$dir), error = function(e) NULL)
  if (is.null(def)) return(.check_rows())
  chain <- attr(def, "chain")
  rows <- list()
  rows[[1L]] <- .tpl_kind_check_rows(def, as.character(o$kind %||% .tpl_kind_of(def))[1L], id, ts$name)
  res <- tryCatch(.report_fold_series_tpl(o, study), error = function(e) NULL)
  if (!is.null(res)) {
    src_ids <- .tpl_fig_source_ids(o, study, id, outs)
    rows[[2L]] <- .tpl_dangling_rows(res, id, ts$name, src_ids, .obj_study_datasets(study))
    # (a source table that is not in the study: one row, not one a card)
    if (!is.null(attr(src_ids, "missing"))) {
      rows[[length(rows) + 1L]] <- .check_rows(
        output_id = id, part = "page", item = "report: ard_source", level = "error",
        message = sprintf(paste0("`ard_source: table:%s` names a report the study does not have: ",
                                 "the figure reads that table's ARD. Name a table of the study."),
                          attr(src_ids, "missing")))
    }
    rows[[length(rows) + 1L]] <- .tpl_ard_arg_rows(def, o, study, id, ts$name)
    rows[[length(rows) + 1L]] <- .tpl_header_note_rows(def, o, study, id, ts$name)
    # (the report's own data rows and the template's analyses, SR1393 K32, SR1394 K33)
    rows[[length(rows) + 1L]] <- .tpl_data_row_rows(o, res, study, id, ts$name)
  }
  rows[[length(rows) + 1L]] <- .tpl_two_processing_rows(def, id, ts$name)
  pfrom <- attr(def, "from")$params
  for (p in attr(def, "untyped")) {
    rows[[length(rows) + 1L]] <- .check_rows(
      output_id = id, part = "template", item = paste0(ts$name, ": params: ", p), level = "error",
      message = sprintf(paste0("%s gives `%s` no `type:`, and no definition it extends ",
                               "types it; write its definition (type:, input: ...) ",
                               "or extend the one that has it."),
                        if (p %in% names(pfrom)) pfrom[[p]] else ts$name, p))
  }
  if (length(chain) > .tpl_chain_note_depth) {
    rows[[length(rows) + 1L]] <- .check_rows(
      output_id = id, part = "template", item = ts$name, level = "note",
      message = sprintf("its template extends %d definitions deep (%s); more than %d is hard to follow.",
                        length(chain), paste(chain, collapse = " -> "), .tpl_chain_note_depth))
  }
  do.call(rbind, rows)
}

# A definition of the chain whose `extends:` takes over two or more
# templates that have processing (params, data, analysis rows: more than a
# style's page and cards), SR1187: an error row naming the template, the
# definition and the parents with processing.  One with processing, and any
# number of styles, is allowed.
.tpl_two_processing_rows <- function(def, id, template) {
  out <- list()
  series <- sub("/.*$", "", template)
  for (m in attr(def, "multi")) {
    proc <- m$parents[m$processing]
    if (length(proc) < 2L) next
    out[[length(out) + 1L]] <- .check_rows(
      output_id = id, part = "template", item = sprintf("%s/%s: extends", series, m$definition),
      level = "error",
      message = sprintf(paste0("template %s: `%s` extends %s, and %s have processing (params, data, ",
                               "analysis rows); a definition extends one template with processing, and ",
                               "any number of styles. Extend one of them, and write what the other ",
                               "does in `%s` or in a style."),
                        template, m$definition, paste(m$parents, collapse = ", "),
                        paste(proc, collapse = " and "), m$definition))
  }
  if (length(out)) do.call(rbind, out) else .check_rows()
}

# The kind stop (plan 12.4): a report of kind `rk` on a definition `def`
# whose kind-bound blocks and cards exclude it, or have no kind in common.
# An error row naming each definition and block or card that does not fit.
.tpl_kind_check_rows <- function(def, rk, id, template) {
  ki <- attr(def, "kind_items")
  kinds <- attr(def, "kinds")
  if (!nrow(ki) || (length(kinds) && rk %in% kinds)) return(.check_rows())
  show <- function(x) {
    paste(sprintf("%s: %s (%s)", x$definition, x$item, gsub("|", ", ", x$kinds, fixed = TRUE)),
          collapse = "; ")
  }
  off <- ki[!vapply(strsplit(ki$kinds, "|", fixed = TRUE), function(k) rk %in% k, NA), , drop = FALSE]
  msg <- if (length(kinds)) {
    sprintf("the report is a %s, and its template %s makes a %s: %s.", rk, template,
            paste(kinds, collapse = " or "), show(off))
  } else {
    sprintf(paste0("its template %s has blocks and cards of no one kind (a table, a listing or a ",
                   "figure): %s."), template, show(ki))
  }
  .check_rows(output_id = id, part = "template", item = paste0(template, ": kind"), level = "error",
              message = msg)
}

# The analysis ids a figure's cards may name besides its own: a figure
# whose ARD is a table's (`page: report: ard_source: table:<id>`) reads
# that report's ARD, so its analysis rows' ids (spec 3-11-5 of the planner,
# SR1206), with the attribute `source` (that id).  NA: the ids are not
# known (an ARD taken in, `import:`; a source whose rows make their ids or
# that does not read) -- no card is checked; with the attribute `missing`
# when the source table is not in the study.  character(): no other ids.
.tpl_fig_source_ids <- function(o, study, id, outs = NULL) {
  if (!identical(as.character(o$kind %||% "")[1L], "figure")) return(character())
  src <- tryCatch(.reads_fig_source(o, id, FALSE), error = function(e) NULL)
  if (is.null(src)) return(character())
  if (identical(src$kind, "import")) return(NA_character_)
  if (!identical(src$kind, "table") || identical(src$id, id)) return(character())
  f <- if (!is.null(study$dir)) file.path(.outputs_dir(study$dir), paste0(src$id, ".yml"))
  if (!src$id %in% names(outs) && !(length(f) && file.exists(f))) {
    return(structure(NA_character_, missing = src$id))
  }
  so <- outs[[src$id]] %||% tryCatch(tfl_read_output(f), error = function(e) NULL)
  an <- if (inherits(so, "tfl_output")) {
    tryCatch(.reads_analyses(so, study)$analyses, error = function(e) NULL)
  }
  if (!is.list(an) || !is.null(names(an))) return(NA_character_)
  if (any(vapply(an, function(a) is.list(a) && !is.null(a[["analyses"]]), NA))) return(NA_character_)
  structure(as.character(unlist(lapply(an, function(a) if (is.list(a)) as.character(unlist(a[["id"]]))[1L]))),
            source = src$id)
}

# A resolved template report's (`out`) ids that name nothing: a data row's
# `subjects_in`, `join` data or `from` that is no data row's id
# (.tpl_row_refs_dangling(); `datasets`: the study's), an analysis
# row's `data:` that is no data row's id, a card's `analysis_id` that is no
# analysis row's id (not when an analysis row makes its ids, `analyses:
# {per: }`).  An error row each.  `more_ids`: the ids of the ARD the report
# reads besides its own (a figure's source table's, .tpl_fig_source_ids());
# NA: not known, no card is checked.
.tpl_dangling_rows <- function(out, id, template, more_ids = character(), datasets = character()) {
  # (a row the report renamed, `new_id:`, 1-10-17-3: what still names the old id says so)
  renamed <- attr(out, "renamed")
  was <- function(ref) {
    if (length(ref) == 1L && !is.na(ref) && ref %in% names(renamed)) {
      sprintf("; the row was renamed to `%s`", renamed[[ref]])
    } else ""
  }
  row_ids <- function(rows) {
    if (!is.list(rows) || !is.null(names(rows))) return(character())
    as.character(unlist(lapply(rows, function(r) if (is.list(r)) as.character(unlist(r[["id"]]))[1L])))
  }
  data_ids <- row_ids(out$ard$analysis_data)
  an <- out$ard$analyses
  an_ids <- row_ids(an)
  item <- character()
  msg <- character()
  # a data row's `subjects_in`, `join`'s data and `from` (when it names a
  # row: an R name of a data row, not a dataset) that no row has -- a
  # template row's id a report renamed (tflplanner 3-6-6-2, #1383 E)
  rows <- .tpl_data_rows_of(out)
  ref <- .tpl_row_refs_dangling(rows, datasets, renamed)
  if (length(ref$item)) {
    item <- c(item, ref$item)
    msg <- c(msg, ref$msg)
  }
  if (is.list(an) && is.null(names(an))) {
    for (a in an) {
      d <- if (is.list(a)) a[["data"]]
      if (is.character(d) && length(d) == 1L && !is.na(d) && !grepl("{", d, fixed = TRUE) &&
          !d %in% data_ids) {
        item <- c(item, sprintf("analysis: %s: data", as.character(unlist(a[["id"]]))[1L] %||% "?"))
        # (SR1395, K34: neither the template nor the report has the row it reads: what to add)
        msg <- c(msg, sprintf(paste0("`data: %s` names no data row (the data rows: %s)%s. Add the row to the ",
                                     "report's `data:`: `- {id: %s, from: <a dataset or a row>, population: <the ",
                                     "set> or subjects_in: <a row>, where: <the condition>}`."), d,
                              if (length(data_ids)) paste(data_ids, collapse = ", ") else "none",
                              was(d), d))
      }
    }
  }
  # what else still reads a renamed row by its old id: a denominator, and R
  # code (a condition, a column made, `then:`) that names it as an object
  if (length(renamed) && is.list(an) && is.null(names(an))) {
    for (a in an) {
      if (!is.list(a)) next
      aid <- as.character(unlist(a[["id"]]))[1L] %||% "?"
      dn <- a[["denominator"]]
      if (is.character(dn) && length(dn) == 1L && !is.na(dn) && dn %in% names(renamed)) {
        item <- c(item, sprintf("analysis: %s: denominator", aid))
        msg <- c(msg, sprintf("`denominator: %s` names no data row (the data rows: %s)%s.", dn,
                              paste(data_ids, collapse = ", "), was(dn)))
      }
    }
  }
  if (length(renamed)) {
    # (every value of a row, an item or a card: R by its parsed names, a text
    # that is the id; `skip`: the keys read above, and the names of things)
    skip_row <- c("id", "from", "subjects_in", "join")
    skip_item <- c("id", "data", "denominator", "label", "note", "purpose", "reason")
    cards <- out$content
    each <- c(lapply(rows, function(r) list(who = sprintf("data: %s", as.character(unlist(r[["id"]]))[1L]),
                                            x = r[setdiff(names(r), skip_row)])),
              lapply(if (is.list(an) && is.null(names(an))) an else list(), function(a) {
                list(who = sprintf("analysis: %s", as.character(unlist(a[["id"]]))[1L] %||% "?"),
                     x = if (is.list(a)) a[setdiff(names(a), skip_item)])
              }),
              # (a table's source, `rework: {source: dataset, data: rec_sub}`)
              if (is.list(out$data) && !is.null(names(out$data))) {
                list(list(who = "content: rework", x = out$data))
              },
              lapply(if (is.list(cards) && !inherits(cards, "tfl_r") && is.null(names(cards))) cards else list(),
                     function(it) {
                       list(who = sprintf("content: %s", if (is.list(it)) it$fn %||% "a card" else "a card"),
                            x = if (is.list(it)) it$args else NULL)
                     }))
    for (e in each) for (old in names(renamed)) {
      if (.tpl_reads_name(e$x, old)) {
        item <- c(item, paste0(e$who, ": R"))
        msg <- c(msg, sprintf("`%s` is read here, and it is no data row (the data rows: %s)%s.", old,
                              paste(data_ids, collapse = ", "), was(old)))
      }
    }
  }
  per <- is.list(an) && any(vapply(an, function(a) is.list(a) && !is.null(a[["analyses"]]), NA))
  if (anyNA(more_ids)) per <- TRUE
  src <- attr(more_ids, "source")
  own_ids <- an_ids
  an_ids <- unique(c(an_ids, more_ids))
  cards <- out$content
  if (!per && is.list(cards) && !inherits(cards, "tfl_r")) {
    for (it in cards) {
      a <- if (inherits(it, "tfl_item")) it$args[["analysis_id"]]
      if (!is.character(a)) next
      ref <- trimws(unlist(strsplit(a, ",", fixed = TRUE)))
      for (r in setdiff(ref[nzchar(ref) & !grepl("{", ref, fixed = TRUE)], an_ids)) {
        item <- c(item, sprintf("content: %s: analysis_id", it$fn))
        msg <- c(msg, if (is.null(src)) {
          sprintf("`analysis_id: %s` names no analysis row (the analysis rows: %s).", r,
                  if (length(an_ids)) paste(an_ids, collapse = ", ") else "none")
        } else {
          sprintf("`analysis_id: %s` names no analysis row (the analysis rows: %s; of %s, the ARD it reads: %s).",
                  r, if (length(own_ids)) paste(own_ids, collapse = ", ") else "none", src,
                  if (length(more_ids)) paste(more_ids, collapse = ", ") else "none")
        })
      }
    }
  }
  if (!length(item)) return(.check_rows())
  .check_rows(rule = "K34", output_id = id, part = "template", item = paste0(template, ": ", item), level = "error",
              message = msg)
}

# A resolved report's data rows: its ARD's, else a figure's flat `data:` list
.tpl_data_rows_of <- function(out) {
  keep <- function(rows) {
    if (!is.list(rows) || !is.null(names(rows))) return(list())
    Filter(function(r) is.list(r) && !inherits(r, "tfl_unset"), rows)
  }
  rows <- keep(out$ard$analysis_data)
  if (!length(rows) && identical(as.character(out$kind %||% "")[1L], "figure")) rows <- keep(out$data)
  rows
}

# The data rows' references to a row no row has: `subjects_in`, `join`'s
# `data`, and `from` when it is an R name of a data row (a lower-case
# letter first) and not a dataset of the study (`datasets`).  A text with
# a "{name}" left (not filled) is not looked at.  list(item, msg)
.tpl_row_refs_dangling <- function(rows, datasets = character(), renamed = character()) {
  one <- function(v) {
    v <- as.character(unlist(v))
    if (length(v) != 1L || is.na(v) || !nzchar(v) || grepl("{", v, fixed = TRUE)) NA_character_ else trimws(v)
  }
  ids <- vapply(rows, function(r) one(r[["id"]]), "")
  ids <- ids[!is.na(ids)]
  have <- if (length(ids)) paste(ids, collapse = ", ") else "none"
  item <- character()
  msg <- character()
  bad <- function(rid, key, ref) {
    item <<- c(item, sprintf("data: %s: %s", rid, key))
    msg <<- c(msg, sprintf("data row `%s`: `%s: %s` names no data row (the data rows: %s)%s.",
                           rid, key, ref, have,
                           if (ref %in% names(renamed)) sprintf("; the row was renamed to `%s`", renamed[[ref]]) else ""))
  }
  for (r in rows) {
    rid <- one(r[["id"]])
    if (is.na(rid)) next
    s <- one(r[["subjects_in"]])
    if (!is.na(s) && !identical(s, "none") && !s %in% ids) bad(rid, "subjects_in", s)
    f <- one(r[["from"]])
    if (!is.na(f) && .adata_name_ok(f) && !f %in% ids && !toupper(f) %in% toupper(datasets)) {
      bad(rid, "from", f)
    }
    jn <- r[["join"]]
    jd <- if (is.list(jn) && !inherits(jn, "tfl_unset")) {
      if (!is.null(names(jn))) jn <- list(jn)
      vapply(jn, function(m) if (is.list(m)) one(m[["data"]]) else NA_character_, "")
    } else if (!is.na(one(jn))) {
      vapply(.join_parts(one(jn)), function(j) if (is.null(j)) NA_character_ else j$data, "")
    }
    for (d in unique(stats::na.omit(jd))) if (!d %in% ids) bad(rid, "join", d)
  }
  list(item = item, msg = msg)
}

# Does any value in `x` (a list, as deep as it goes) read the name `old`: R
# (`!r`, or a text that parses) by the names of its parsed code -- a string or
# a comment is no name --, an R text that does not parse by its words, any
# other text only when it is the name itself
.tpl_reads_name <- function(x, old) {
  if (is.null(x) || inherits(x, "tfl_unset")) return(FALSE)
  if (is.data.frame(x) || (is.list(x) && !inherits(x, "tfl_r"))) {
    return(any(vapply(unclass(x), .tpl_reads_name, NA, old = old)))
  }
  if (!is.character(x) && !inherits(x, "tfl_r")) return(FALSE)
  v <- as.character(unclass(x))
  is_r <- inherits(x, "tfl_r")
  any(vapply(v[!is.na(v)], function(t) {
    e <- tryCatch(parse(text = t, keep.source = FALSE), error = function(err) NULL)
    if (!is.null(e)) return(old %in% all.names(e))
    is_r && grepl(paste0("(^|[^A-Za-z0-9._])", gsub(".", "\\.", old, fixed = TRUE), "($|[^A-Za-z0-9._])"), t)
  }, NA))
}


# the keys of a data row that are added to the row above's (SR1379, SR1380)
.row_both_keys <- c("then", "where")

# ---- a row's `then:` and `where:` written in two places hold both ----------
# A data row of an id the definition above has (a report's over its template's,
# a template's over the one it extends): `where:` adds its conditions to the
# row above's (those of the row above first; one that stands in both once), and
# `then:` runs before the row above's step (the nearest to the report first).
# `!unset` takes the row above's key away (the key is then the row's own
# alone), `code:` replaces the row whole.  To replace a condition or a step of
# a template, give the row's work to a data row of its own (another id, with
# `code:` or what the analysis reads) -- the template's row stays what it is.
# `base_owner`: the definition that wrote the row above (the owner of a step
# is kept on it, `tfl_owner`, as the comment of the written program)
.row_both <- function(key, base, over, nm, id, base_owner, where) {
  if (identical(key, "where")) {
    return(.where_both(base, over, paste0("the template", if (!is.null(base_owner)) paste0(" ", base_owner)),
                       if (nm == "report") "the report" else paste0("the template ", nm)))
  }
  .then_both(base, over, nm, id, base_owner, where)
}

# The same R text? Compared as parsed expressions (a blank, a line break, a
# quote style do not make two conditions); as trimmed text when one does not
# parse (it has a `{name}` still to fill)
.r_same <- function(a, b) {
  a <- as.character(unclass(a))[1L]
  b <- as.character(unclass(b))[1L]
  pa <- tryCatch(str2lang(a), error = function(e) NULL)
  pb <- tryCatch(str2lang(b), error = function(e) NULL)
  if (is.null(pa) || is.null(pb)) return(identical(trimws(a), trimws(b)))
  identical(pa, pb)
}

# A step's text with `|>` put after its last code, on that line, whatever
# follows (a comment, a blank line, CRLF): the text parsed (a `{name}` still
# to fill read as a name of the same length), the pipe set after the last
# token that is not a comment
.pipe_after <- function(x) {
  x <- gsub("\r\n?", "\n", as.character(unclass(x))[1L])
  x <- sub("[[:space:]]+$", "", x)
  chk <- x
  m <- gregexpr("\\{[^{}]*\\}", chk)
  regmatches(chk, m) <- lapply(regmatches(chk, m), function(h) vapply(h, function(z) strrep("x", nchar(z)), ""))
  pd <- tryCatch(utils::getParseData(parse(text = chk, keep.source = TRUE)), error = function(e) NULL)
  if (!is.null(pd)) pd <- pd[pd$terminal & pd$token != "COMMENT", , drop = FALSE]
  if (is.null(pd) || !nrow(pd)) {
    # (it does not parse: the pipe at the end of the last line that has no comment)
    return(paste0(x, " |>"))
  }
  last <- pd[which.max(pd$line2 * 100000L + pd$col2), ]
  ln <- strsplit(x, "\n", fixed = TRUE)[[1L]]
  ln[last$line2] <- paste0(substr(ln[last$line2], 1L, last$col2), " |>", substring(ln[last$line2], last$col2 + 1L))
  paste(ln, collapse = "\n")
}

# the conditions of a `where` value, as they are (each with its class)
.where_items <- function(x) {
  if (is.null(x) || .tpl_is_unset(x)) return(list())
  if (is.list(x) && is.null(names(x)) && !inherits(x, "tfl_r")) {
    return(unlist(lapply(x, .where_items), recursive = FALSE))
  }
  it <- attr(x, "tfl_where_items")
  if (!is.null(it)) return(lapply(it, if (inherits(x, "tfl_r")) tfl_r else identity))
  if (is.character(x) && length(x) > 1L) return(.where_norm(x))
  if (length(x) == 1L && is.na(x)) return(list())
  list(x)
}

.where_both <- function(base, over, base_owner = "the template", over_owner = "the report") {
  # (a sentinel item `# condition of <whose>` stands before each owner's
  # conditions; .where_join() reads it and says so in the written condition)
  sentinel <- function(who) tfl_r(paste0("# condition of ", who))
  is_sentinel <- function(v) is.character(v) && grepl("^# condition of ", as.character(unclass(v))[1L])
  clean <- function(v) trimws(as.character(unclass(v))[1L])
  b <- .where_items(base)
  o <- Filter(Negate(is_sentinel), .where_items(over))
  seen <- Filter(Negate(is_sentinel), b)
  o <- o[!vapply(o, function(z) any(vapply(seen, function(y) .r_same(y, z), NA)), NA)]
  if (!length(b) && !length(o)) return(NULL)
  if (!length(o)) return(base)
  if (!length(b)) return(over)
  out <- c(if (!is_sentinel(b[[1L]])) list(sentinel(base_owner)), b, list(sentinel(over_owner)), o)
  out
}

# the step of a `then` with no comment of its own, whose it is
.then_owned <- function(x, owner, report) {
  x <- as.character(unclass(x))[1L]
  if (grepl("^# (the report's|step of) ", x)) return(x)
  paste0(if (report) "# the report's step" else paste0("# step of the template ", owner), "\n", x)
}

.then_both <- function(base, over, nm, id, base_owner, where) {
  btxt <- trimws(as.character(unclass(base))[1L])
  otxt <- trimws(as.character(unclass(over))[1L])
  if (.r_same(btxt, otxt)) return(over)
  bo <- attr(base, "tfl_owner") %||% base_owner %||% "above"
  tag <- inherits(over, "tfl_r") || inherits(base, "tfl_r")
  res <- paste0(.pipe_after(.then_owned(over, nm, nm == "report")), "\n",
                .then_owned(base, bo, FALSE))
  if (tag) res <- tfl_r(res) else attr(res, "tfl_owner") <- nm
  res
}

# After the rows are filled: a step of the template that is the same R as one
# before it in the same `then:` is done once (#1614).  A report that has the
# template's step written out (a screen wrote the resolved rows into it, or a
# person did) has it twice: the report's, then "# step of the template ...".
# The texts are compared as R (comments and layout do not count), only after
# the template's `{...}` are filled; a step is dropped only when it is the
# same as an earlier one of the row, or when the template's steps together,
# in their order, are the same as the report's one step.  Anything else
# stays (a step that is not the same, one written twice inside one piece).
.then_ast <- function(code) {
  e <- tryCatch(parse(text = paste0(code, "\nidentity()"), keep.source = FALSE), error = function(err) NULL)
  if (is.null(e)) return(NULL)
  if (length(e) == 1L && is.call(e[[1L]]) && identical(e[[1L]][[1L]], as.name("identity")) && length(e[[1L]]) == 2L) {
    return(list(ast = e[[1L]][[2L]], pipe = TRUE))
  }
  if (length(e) == 2L && identical(e[[2L]], quote(identity()))) return(list(ast = e[[1L]], pipe = FALSE))
  NULL
}

.then_pieces <- function(th) {
  ln <- strsplit(th, "\n", fixed = TRUE)[[1L]]
  hd <- grep("^# (the report's step|step of the template .*)$", ln)
  if (!length(hd) || hd[1L] != 1L) return(NULL)
  end <- c(hd[-1L] - 1L, length(ln))
  lapply(seq_along(hd), function(i) list(
    header = ln[hd[i]], code = paste(if (end[i] > hd[i]) ln[(hd[i] + 1L):end[i]], collapse = "\n"),
    template = grepl("^# step of the template ", ln[hd[i]])))
}

.then_once_one <- function(th) {
  pc <- .then_pieces(th)
  if (length(pc) < 2L) return(th)
  ast <- lapply(pc, function(z) .then_ast(z$code))
  keep <- rep(TRUE, length(pc))
  same <- function(a, b) !is.null(a) && !is.null(b) && identical(a$ast, b$ast)
  for (k in seq_along(pc)[-1L]) {
    if (!pc[[k]]$template) next
    if (any(vapply(which(keep[seq_len(k - 1L)]), function(j) same(ast[[j]], ast[[k]]), NA))) keep[k] <- FALSE
  }
  # (the report's one step that is the template's steps together, in their order)
  tpl <- which(keep & vapply(pc, function(z) z$template, NA))
  if (length(tpl) > 1L && !is.null(ast[[1L]]) && !any(vapply(ast[tpl], is.null, NA))) {
    joined <- tryCatch(str2lang(paste(vapply(ast[tpl], function(a) paste(deparse(a$ast, width.cutoff = 500L), collapse = " "), ""),
                                      collapse = " |> ")), error = function(err) NULL)
    mine <- if (!is.null(joined)) tryCatch(str2lang(paste(deparse(ast[[1L]]$ast, width.cutoff = 500L), collapse = " ")), error = function(err) NULL)
    if (!is.null(joined) && identical(joined, mine)) keep[tpl] <- FALSE
  }
  if (all(keep)) return(th)
  out <- pc[keep]
  txt <- vapply(out, function(z) paste0(z$header, "\n", z$code), "")
  # (the last piece left has no pipe after it: the one the join put there goes)
  la <- .then_ast(out[[length(out)]]$code)
  if (!is.null(la) && isTRUE(la$pipe)) {
    txt[length(txt)] <- sub("[[:space:]]*[|]>(?=[[:space:]]*(#[^\n]*)?[[:space:]]*$)", "", txt[length(txt)], perl = TRUE)
  }
  paste(txt, collapse = "\n")
}

.rows_then_once <- function(rows) {
  if (!is.list(rows) || !is.null(names(rows))) return(rows)
  for (i in seq_along(rows)) {
    r <- rows[[i]]
    th <- if (is.list(r)) r[["then"]]
    if (is.null(th) || !is.character(th)) next
    txt <- as.character(unclass(th))[1L]
    if (!grepl("# step of the template ", txt, fixed = TRUE)) next
    new <- .then_once_one(txt)
    if (identical(new, txt)) next
    nth <- th
    nth[1L] <- new
    r[["then"]] <- nth
    rows[[i]] <- r
  }
  rows
}

# After the rows are filled: of the steps of a row's `then:` (the pieces the
# comments mark), a step that removes or renames a column a later one needs
.rows_then_check <- function(rows, where) {
  if (!is.list(rows) || !is.null(names(rows))) return(invisible())
  for (r in rows) {
    th <- if (is.list(r)) r[["then"]]
    if (is.null(th) || !is.character(th)) next
    th <- as.character(unclass(th))[1L]
    if (!grepl("# step of the template ", th, fixed = TRUE)) next
    seg <- strsplit(th, "\\|>[^\n]*\n(?=# (the report's|step of the template) )", perl = TRUE)[[1L]]
    if (length(seg) < 2L) next
    own <- function(x) {
      m <- regmatches(x, regexpr("# step of the template [^\n]*", x))
      if (length(m)) sub("# step of the template ", "", m) else "the report"
    }
    for (i in seq_len(length(seg) - 1L)) {
      for (j in (i + 1L):length(seg)) {
        .then_check_columns(seg[[i]], seg[[j]], as.character(unlist(r[["id"]]))[1L], where, own(seg[[j]]))
      }
    }
  }
  invisible()
}

# the columns a step removes or renames (select(-X), rename(new = X),
# mutate(X = NULL)) that the step after it names: the message names the
# column, the row and the report, not a failure of dplyr deep in the program
.then_check_columns <- function(over, base, id, where, base_owner) {
  e <- tryCatch(parse(text = over, keep.source = FALSE), error = function(err) NULL)
  if (is.null(e)) return(invisible())
  gone <- character()
  walk <- function(x) {
    if (is.call(x)) {
      f <- x[[1L]]
      fn <- if (is.call(f) && length(f) == 3L) as.character(f[[3L]]) else if (is.name(f)) as.character(f) else ""
      args <- as.list(x)[-1L]
      if (any(fn == c("select", "relocate"))) {
        for (a in args) if (is.call(a) && as.character(a[[1L]])[1L] %in% c("-", "!")) {
          gone <<- c(gone, setdiff(all.names(a[[2L]]), c("c", "all_of", "any_of", "starts_with", "ends_with", "contains")),
                     unlist(lapply(all.vars(a[[2L]]), identity)))
          gone <<- c(gone, unlist(Filter(is.character, as.list(a[[2L]]))))
          if (is.call(a[[2L]])) gone <<- c(gone, unlist(lapply(as.list(a[[2L]])[-1L], function(z) if (is.character(z)) z)))
        }
      } else if (fn == "rename") {
        for (a in args) if (is.name(a) || is.character(a)) gone <<- c(gone, as.character(a))
      } else if (any(fn == c("mutate", "transmute"))) {
        nm_ <- names(args)
        for (i in seq_along(args)) if (is.null(args[[i]]) && nzchar(nm_[i] %||% "")) gone <<- c(gone, nm_[i])
      }
      for (a in as.list(x)) walk(a)
    }
  }
  for (ex in e) walk(ex)
  gone <- unique(gone[nzchar(gone)])
  if (!length(gone)) return(invisible())
  be <- tryCatch(parse(text = base, keep.source = FALSE), error = function(err) NULL)
  if (is.null(be)) return(invisible())
  need <- unique(c(all.names(be), unlist(lapply(utils::getParseData(parse(text = base, keep.source = TRUE))$text, identity))))
  need <- gsub("^[\"']|[\"']$", "", need)
  hit <- intersect(gone, need)
  if (length(hit)) {
    stop(sprintf(paste0("%s: the `then:` of data row `%s` removes or renames the column %s, which the step of %s ",
                        "after it needs. Keep the column in the report's step, or take the template's step away with ",
                        "`then: !unset` and do its work in the report's own."),
                 where, id, paste0("`", hit, "`", collapse = ", "),
                 if (identical(base_owner, "above")) "the template" else paste0("the template ", base_owner)),
         call. = FALSE)
  }
  invisible()
}

# the rows without the `tfl_owner` of their steps
.rows_strip_owner <- function(rows) {
  if (!is.list(rows) || !is.null(names(rows))) return(rows)
  lapply(rows, function(r) {
    if (is.list(r) && !is.null(r[["then"]])) attr(r[["then"]], "tfl_owner") <- NULL
    r
  })
}
