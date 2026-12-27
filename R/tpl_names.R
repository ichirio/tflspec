# The `{name}` a template's cards write (SR1536) and the params no card uses (SR1537).
#
# A `{name}` in a card, a derive, a check, a data or analysis row or the page of a
# template is filled from a param or a derive of that name (.tr_fill()).  One that
# is neither is left as written, with no word: a typo prints in the table.  It is a
# slot of the run when it is a token of the page and the study (`{PAGE}`,
# `{STUDY_ID}`, the study's own tokens: upper case) or one of a column header's
# (`{col}`, `{col1}`, `{n}`, `{n1}`: what plan_col_header() fills for each column).
# The names an `each:` or `pairs:` entry gives its items (`{item}`, `{index}`, the
# keys of the items) and an analysis row's own `params:` are its own scope.

# the names that are slots of the run, not params
.tpl_slot_name <- function(nm) grepl("^[A-Z][A-Z0-9_]*$", nm) || grepl("^(col|n)[0-9]*$", nm)

# the `{name}`s a text writes (a doubled brace is a brace, as .tr_text() reads it)
.tpl_text_refs <- function(x) {
  m <- unlist(regmatches(x, gregexpr(paste0("\\{\\{|\\}\\}|", .tr_ref_re), x, perl = TRUE)))
  m <- m[!m %in% c("{{", "}}")]
  unique(substr(m, 2L, nchar(m) - 1L))
}

# the refs of a value, each with its place: list(name, at)
.tpl_refs_of <- function(x, at, scope = character()) {
  out <- list()
  if (is.character(x)) {
    for (r in setdiff(.tpl_text_refs(x), scope)) out[[length(out) + 1L]] <- list(name = r, at = at)
  } else if (is.list(x) && !inherits(x, "tfl_unset")) {
    nms <- names(x)
    # (an entry that names its own scope: an analysis row's `params: [a, b]`)
    own <- if (!is.null(nms) && "params" %in% nms && is.character(x[["params"]])) x[["params"]] else character()
    for (i in seq_along(x)) {
      k <- if (!is.null(nms) && nzchar(nms[i])) nms[i] else NA_character_
      if (!is.na(k) && k %in% c("description", "help", "params")) next
      lab <- if (!is.na(k)) k else NULL
      if (is.null(lab) && is.list(x[[i]]) && length(names(x[[i]])) == 1L) lab <- names(x[[i]])
      out <- c(out, .tpl_refs_of(x[[i]], c(at, lab %||% sprintf("[%d]", i)), c(scope, own)))
    }
  }
  out
}

# Every `{name}` of a definition that a card, derive, check, data row, analysis row
# or the page writes, with its place; a derive entry that gives its items names
# (`each:`, `pairs:`) is read for its `each:` / `pairs:` list only
.tpl_refs <- function(y, derive = TRUE) {
  out <- list()
  for (k in setdiff(names(y), c("name", "label", "ai", "extends", "groups", "description", "params", "derive"))) {
    parts <- y[[k]]
    if (is.list(parts) && is.null(names(parts))) {
      for (i in seq_along(parts)) {
        card <- parts[[i]]
        what <- if (is.list(card) && length(names(card))) names(card)[1L] else NULL
        id <- if (is.list(card) && is.character(card[["id"]])) card[["id"]][1L]
        at <- paste0(k, " step", if (!is.null(id)) paste0(" `", id, "`") else sprintf(" %d", i),
                     if (!is.null(what) && !identical(what, "id")) paste0(" (", what, ")"))
        # (the card's first key is its function: the step names it)
        sc <- if (is.list(card) && is.character(card[["params"]])) card[["params"]] else character()
        for (j in seq_along(card)) {
          kj <- if (is.list(card) && !is.null(names(card))) names(card)[j] else NA_character_
          out <- c(out, .tpl_refs_of(card[[j]], if (!is.na(kj) && identical(kj, what)) at else c(at, kj %||% sprintf("[%d]", j)), sc))
        }
      }
    } else {
      out <- c(out, .tpl_refs_of(parts, k))
    }
  }
  for (d in if (derive) names(y$derive)) {
    e <- y$derive[[d]]
    if (is.list(e) && any(c("each", "pairs") %in% names(e))) e <- e[intersect(c("each", "pairs"), names(e))]
    out <- c(out, .tpl_refs_of(e, paste0("derive ", d)))
  }
  out
}

# The `{name}`s of a template that no param, no derive and no slot of the run gives:
# a data frame of name, at, near
.tpl_undefined <- function(y) {
  have <- c(names(y$params), names(y$derive))
  hit <- Filter(function(r) !r$name %in% have && !.tpl_slot_name(r$name), .tpl_refs(y))
  if (!length(hit)) return(data.frame(name = character(), at = character(), near = character()))
  d <- data.frame(name = vapply(hit, `[[`, "", "name"), at = vapply(hit, function(r) paste(r$at, collapse = ": "), ""),
                  stringsAsFactors = FALSE)
  d <- d[!duplicated(d), , drop = FALSE]
  d$near <- vapply(d$name, function(n) .near_name(n, have), "")
  d
}

# The stop of the resolver: the template, the step and the name, with the nearest name
.tpl_undefined_stop <- function(y, template, who) {
  d <- .tpl_undefined(y)
  if (!nrow(d)) return(invisible())
  one <- function(i) sprintf("{%s} in %s%s", d$name[i], d$at[i],
                             if (!is.na(d$near[i]) && nzchar(d$near[i])) sprintf(" (did you mean {%s}?)", d$near[i]) else "")
  stop(sprintf(paste0("%s: %s writes %s, and it has no param or derive of that name and it is no slot of the run ",
                      "(such as {PAGE} or {STUDY_ID}); a typo prints as written."),
               who, template, paste(vapply(seq_len(min(nrow(d), 5L)), one, ""), collapse = "; ")),
       call. = FALSE)
}

# The params no card uses: a card, a derive, a check, a data or analysis row or the
# page writes no `{name}` of it, directly or by a derive that does
.tpl_unused_params <- function(y) {
  if (!length(y$params)) return(character())
  used <- vapply(.tpl_refs(y, derive = FALSE), `[[`, "", "name")
  # (a param's default or another param's text may name it too: it is then read)
  inner <- lapply(y$params, function(p) if (is.list(p)) .tpl_refs_of(p[setdiff(names(p), c("description", "help", "label", "sample", "columns"))], "p"))
  used <- c(used, unlist(lapply(inner, function(l) vapply(l, `[[`, "", "name"))))
  # (a derive that is used makes its own refs used)
  repeat {
    d <- intersect(unique(used), names(y$derive))
    more <- unlist(lapply(d, function(n) vapply(.tpl_refs_of(y$derive[[n]], n), `[[`, "", "name")))
    more <- as.character(more)
    if (!length(setdiff(more, used))) break
    used <- c(used, more)
  }
  setdiff(names(y$params), used)
}

# tfl_check_spec(): the params of a report's template that no card uses, a note each
# (spec 1-8-2-2, SR1537): params are the template designer's to give, so it is no error
.check_unused_param_rows <- function(study, ids, outs) {
  rows <- list(.check_rows())
  for (id in ids) {
    o <- outs[[id]]
    nm <- tryCatch(.tpl_name_in(o$template$name), error = function(e) NULL)
    if (is.null(nm) || !length(nm) || is.na(nm)) next
    y <- tryCatch(.tpl_def(nm, study$dir), error = function(e) NULL)
    if (is.null(y)) next
    un <- .tpl_unused_params(y)
    if (!length(un)) next
    rows[[length(rows) + 1L]] <- .check_rows(
      output_id = id, part = "template", item = paste0(nm, ": ", un), level = "note",
      message = sprintf(paste0("%s: the template's param `%s` is used by no card, derive, check or row of %s: ",
                               "giving it changes nothing."), id, un, nm))
  }
  do.call(rbind, rows)
}

# ---- a condition param's value that drops the template's default condition (SR1539) ----

# The variables a condition names: the one reader of them, so that the plain form (a
# map of variable and value, tflspec#1605) is one more line.  `x`: R text (`!r`),
# a list of them, or a map whose keys are the variables
.condition_vars <- function(x) {
  if (is.null(x) || inherits(x, "tfl_unset")) return(character())
  if (is.list(x) && !is.null(names(x)) && all(nzchar(names(x))) && !inherits(x, "tfl_r")) return(names(x))
  if (is.list(x)) return(unique(unlist(lapply(x, .condition_vars), use.names = FALSE)))
  txt <- as.character(unclass(x))
  unique(unlist(lapply(txt, function(t) {
    tryCatch(all.vars(parse(text = t, keep.source = FALSE)), error = function(e) character())
  }), use.names = FALSE))
}

# tfl_check_spec(): a report's value for a condition param (`input: condition`) that
# uses no variable of the template's default condition: the default is replaced, and
# its condition is no longer applied (a warning; the replacing stays)
.check_condition_default_rows <- function(study, ids, outs) {
  rows <- list(.check_rows())
  for (id in ids) {
    o <- outs[[id]]
    nm <- tryCatch(.tpl_name_in(o$template$name), error = function(e) NULL)
    if (is.null(nm) || !length(nm) || is.na(nm)) next
    y <- tryCatch(.tpl_def(nm, study$dir), error = function(e) NULL)
    if (is.null(y)) next
    for (p in names(y$params)) {
      def <- y$params[[p]]
      if (!identical(def[["input"]], "condition")) next
      given <- o$template$args[[p]]
      if (is.null(given) || inherits(given, "tfl_unset") || (is.character(given) && !any(nzchar(given)))) next
      base <- def[["default"]]
      if (is.null(base) || inherits(base, c("tfl_unset", "tfl_series"))) next
      dv <- .condition_vars(base)
      if (!length(dv) || length(intersect(dv, .condition_vars(given)))) next
      shown <- paste(as.character(unclass(base)), collapse = " ")
      rows[[length(rows) + 1L]] <- .check_rows(
        output_id = id, part = "template", item = paste0("template: ", p), level = "warning",
        message = sprintf(paste0("%s: `%s` replaces the template's default condition `%s`, and uses none of its ",
                                 "variables (%s): that condition is no longer applied. Write it again in `%s` if it should stay."),
                          id, p, shown, paste(dv, collapse = ", "), p))
    }
  }
  do.call(rbind, rows)
}
