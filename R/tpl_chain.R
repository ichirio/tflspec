# ---- a template definition and its `extends:` chain (plan 21, PR-3a) ------------
#
# A template definition is one file of a series, templates/<name>.yml.  It
# names itself (`name:`, its file's name) and may extend one other
# definition of the same series (`extends: <name>`): the series is closed,
# so a parent is looked for only next to the definition (never in another
# series folder).  The chain is read leaf first, then folded root -> leaf
# with one merge rule by value type (.tpl_def_over()), so its result has the
# shape of one file: tfl_template_resolve(), tfl_arg_defs(template = ) and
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
#                                  removes the row (.rows_over())
#   content                        the cards (.cards_over())
#   page                           a call's arguments by name, a band's lines by
#                                  number and a line's cells (.page_over())
#   other lists (check)            the later replaces whole
#   `<key>: !unset`                removes the key
#
# The result carries attributes: "chain" (the definitions' names, root
# first), "file" (the leaf's file), "files" (each definition's file, root
# first), "from" (the definition each param, default, row and card came
# from) and "untyped" (the params a definition gives only a `default:` for
# with no definition above typing them; tfl_check_spec() stops on them).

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
  leaf <- .template_file(template, study_dir)
  dir <- dirname(leaf)
  handlers <- if (identical(tags, "arg")) .arg_yaml_handlers() else .series_handlers()
  defs <- list()
  files <- character()
  seen <- character()
  nm <- sub("[.]yml$", "", basename(leaf))
  f <- leaf
  repeat {
    if (nm %in% seen) {
      stop(sprintf("template %s: extends: goes round: %s.", template,
                   paste(c(seen, nm), collapse = " -> ")), call. = FALSE)
    }
    y <- .tpl_def_read(f, handlers)
    .tpl_def_check(y, nm, f)
    seen <- c(seen, nm)
    defs <- c(list(y), defs)
    files <- c(f, files)
    p <- y[["extends"]]
    if (is.null(p)) break
    f <- file.path(dir, paste0(p, ".yml"))
    if (!file.exists(f)) {
      stop(sprintf(paste0("template %s: %s extends %s, and there is no %s (a definition extends ",
                          "one of its own series, in the same folder)."),
                   template, nm, p, f), call. = FALSE)
    }
    nm <- p
  }
  chain <- rev(seen)
  out <- list()
  from <- list(params = character(), defaults = character(), data = character(),
               analysis = character(), groups = character(), content = character())
  untyped <- character()
  for (i in seq_along(defs)) {
    r <- .tpl_def_over(out, defs[[i]], chain[[i]], from)
    out <- r$def
    from <- r$from
    untyped <- c(setdiff(untyped, r$typed), r$untyped)
  }
  out[["extends"]] <- NULL
  out$name <- chain[[length(chain)]]
  structure(out, chain = chain, file = leaf, files = files, from = from, untyped = unique(untyped))
}

# One definition file as read (an empty file: an empty map)
.tpl_def_read <- function(f, handlers) {
  y <- .yaml_read(f, handlers = handlers)
  if (is.null(y)) y <- list()
  if (!is.list(y) || (length(y) && !.series_is_map(y))) {
    stop(f, ": a template definition is a map of its keys.", call. = FALSE)
  }
  y
}

# One definition's own form: its keys a closed list (an old key stops with
# its new form, R/spec_old_forms.R), `name:` its file's name, `extends:` one
# name of a definition of its series
.tpl_def_check <- function(y, stem, file) {
  .spec_keys_raise(.spec_keys_find(y, "template", file))
  nm <- y[["name"]]
  if (!is.character(nm) || length(nm) != 1L || is.na(nm) || !identical(nm, stem)) {
    stop(sprintf("%s: a template definition names itself: write `name: %s` (its file's name)%s.",
                 file, stem,
                 if (is.character(nm) && length(nm) == 1L) sprintf(", not `name: %s`", nm) else ""),
         call. = FALSE)
  }
  p <- y[["extends"]]
  if (!is.null(p) && (!is.character(p) || length(p) != 1L || is.na(p) || is.object(p) ||
                      !grepl("^[A-Za-z][A-Za-z0-9_]*$", p))) {
    shown <- if (is.character(p) && length(p) == 1L) p else
      tryCatch(paste(deparse(unclass(p)), collapse = " "), error = function(e) "?")
    stop(sprintf(paste0("%s: `extends:` names the one definition it extends, of the same series ",
                        "(`extends: standard_table`), not %s."), file, shown), call. = FALSE)
  }
  invisible()
}

# A definition (`over`, named `nm`) over the fold so far (`base`); `from`
# says where each param, default, row and card came from.  list(def, from,
# untyped: the params `over` adds with only a `default:`, typed: the names
# `over` types)
.tpl_def_over <- function(base, over, nm, from) {
  untyped <- character()
  typed <- character()
  for (k in names(over)) {
    v <- over[[k]]
    if (.tpl_is_unset(v)) {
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
  list(def = base, from = from, untyped = untyped, typed = typed)
}

# A map over a map by name: a name's value replaced whole, `!unset` removes
# the name, a new name appended (a value that is not a map replaces whole)
.tpl_map_over <- function(base, over) {
  if (!.tpl_is_map(over)) return(over)
  out <- if (.tpl_is_map(base)) base else list()
  for (k in names(over)) {
    if (.tpl_is_unset(over[[k]])) out[[k]] <- NULL else out[k] <- list(over[[k]])
  }
  out
}

# The params over the params above: by name, a definition key by key.  A
# new name with only `default:` has no type (`untyped`).
.tpl_params_over <- function(base, over, nm, from, defaults) {
  if (!is.list(over) || (length(over) && !.series_is_map(over))) {
    stop(sprintf("template %s: params: is a map of argument definitions.", nm), call. = FALSE)
  }
  out <- if (.tpl_is_map(base)) base else list()
  untyped <- character()
  typed <- character()
  for (p in names(over)) {
    d <- over[[p]]
    if (.tpl_is_unset(d)) {
      out[[p]] <- NULL
      from <- from[names(from) != p]
      defaults <- defaults[names(defaults) != p]
      next
    }
    if (!is.list(d) || is.object(d) || (length(d) && !.series_is_map(d))) {
      stop(sprintf("template %s: params: %s is a map of its definition's keys (type:, default: ...).",
                   nm, p), call. = FALSE)
    }
    if (p %in% names(out) && is.list(out[[p]])) {
      for (key in names(d)) out[[p]][key] <- list(d[[key]])
    } else {
      out[p] <- list(d)
      if (length(d) && all(names(d) == "default")) untyped <- c(untyped, p)
    }
    if ("type" %in% names(d)) typed <- c(typed, p)
    from[[p]] <- nm
    if ("default" %in% names(d)) defaults[[p]] <- nm
  }
  list(params = out, from = from, defaults = defaults, untyped = untyped, typed = typed)
}

# Rows by `id:` (a template's data and analysis rows over its parent's, a
# report's data rows over its template's): a row of an id already there is
# rewritten key by key -- a row with `code:` (not `!unset`) replaces it
# whole --, a new id is appended, `!unset {id: x}` removes the row of id x
# (one there must be).  A list that is not rows (a figure's data map, the
# steps form) replaces whole.  `nm`, the definition (or "report") the rows
# come from, recorded in `from` by id.  list(rows, from)
.rows_over <- function(base, over, nm = "report", from = character(), where = nm) {
  is_rows <- function(x) is.null(x) || (is.list(x) && !is.object(x) && is.null(names(x)))
  if (!is_rows(base) || !is_rows(over)) return(list(rows = over, from = character()))
  rows <- base %||% list()
  ids <- function() vapply(rows, function(e) {
    id <- if (is.list(e) && !is.object(e)) e$id
    as.character(unlist(id) %||% NA_character_)[1L]
  }, "")
  for (r in over %||% list()) {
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
    id <- if (is.list(r) && !is.object(r)) as.character(unlist(r$id) %||% NA_character_)[1L] else NA_character_
    k <- if (is.na(id)) NA_integer_ else match(id, ids())
    if (is.na(k)) {
      rows <- c(rows, list(r))
    } else if (!is.null(r$code) && !.tpl_is_unset(r$code)) {
      rows[[k]] <- r
    } else {
      for (key in names(r)) rows[[k]][key] <- list(r[[key]])
    }
    if (!is.na(id)) from[[id]] <- nm
  }
  list(rows = rows, from = from)
}

# The cards over the cards above: appended in chain order (package 2 of
# PR-3a puts the creators first and replaces or removes by `id:`)
.cards_over <- function(base, over, nm, from = character()) {
  if (!is.list(over) || is.object(over)) return(list(cards = over, from = rep(nm, length(over))))
  base <- if (is.list(base) && !is.object(base)) base else list()
  list(cards = c(base, over), from = c(from, rep(nm, length(over))))
}

# ---- tfl_check_spec(): the chain's own rows --------------------------------------

# The rows of a report's template definition (`o` a report as read, `id`
# its id; `study` the study spec): a param a definition gives only a
# `default:` for that no definition types (an error); a chain of more than
# .tpl_chain_note_depth definitions (a note).  None for a report on no series
# template, or one whose definition cannot be read (its resolve says why).
.tpl_chain_check_rows <- function(o, study, id) {
  ts <- tryCatch(.tpl_spec_of(o), error = function(e) NULL)
  if (is.null(ts) || !grepl("/", ts$name, fixed = TRUE)) return(.check_rows())
  def <- tryCatch(.tpl_def(ts$name, study$dir), error = function(e) NULL)
  if (is.null(def)) return(.check_rows())
  chain <- attr(def, "chain")
  rows <- list()
  for (p in attr(def, "untyped")) {
    rows[[length(rows) + 1L]] <- .check_rows(
      output_id = id, part = "template", item = paste0(ts$name, ": params: ", p), level = "error",
      message = sprintf(paste0("%s gives `%s` only a `default:`, and no definition it extends ",
                               "defines it (no type); write its definition (type:, input: ...) ",
                               "or extend the one that has it."),
                        attr(def, "from")$defaults[[p]] %||% ts$name, p))
  }
  if (length(chain) > .tpl_chain_note_depth) {
    rows[[length(rows) + 1L]] <- .check_rows(
      output_id = id, part = "template", item = ts$name, level = "note",
      message = sprintf("its template extends %d definitions deep (%s); more than %d is hard to follow.",
                        length(chain), paste(chain, collapse = " -> "), .tpl_chain_note_depth))
  }
  if (!length(rows)) return(.check_rows())
  do.call(rbind, rows)
}
