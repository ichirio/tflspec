# The `{name}` a template's cards write (SR1536) and the params no card uses (SR1537).
#
# A `{name}` in a card, a derive, a check, a data or analysis row or the page of a
# template is filled from a param or a derive of that name (.tr_fill()).  One that
# is neither is left as written, with no word: a typo prints in the table.  It is a
# slot of the run when it is a token of the page and the study (`{PAGE}`,
# `{STUDY_ID}`, the study's own tokens: upper case), one of a column header's (`{col}`, `{col1}`, `{n}`,
# `{n1}`: what plan_col_header() fills for each column) or a cell's statistic (`{p}`, `{mean}`).
# The names an `each:` or `pairs:` entry gives its items (`{item}`, `{index}`, the
# keys of the items) and an analysis row's own `params:` are its own scope.

# the names that are slots of the run, not params
.tpl_slot_name <- function(nm, stats = character()) {
  # (a cell's statistics: `{n} ({p})`, `{mean}`, `{p25}`)
  grepl("^[A-Z][A-Z0-9_]*$", nm) || grepl("^(col|n)[0-9]*$", nm) || nm %in% stats
}

# the `{name}`s a text writes (a doubled brace is a brace, as .tr_text() reads it)
.tpl_text_refs <- function(x) {
  m <- unlist(regmatches(x, gregexpr(paste0("\\{\\{|\\}\\}|", .tr_ref_re), x, perl = TRUE)))
  m <- m[!m %in% c("{{", "}}")]
  unique(substr(m, 2L, nchar(m) - 1L))
}

# the refs of a value, each with its place: list(name, at)
.tpl_refs_of <- function(x, at, scope = character(), skip = character()) {
  out <- list()
  if (is.character(x)) {
    for (r in setdiff(.tpl_text_refs(x), scope)) out[[length(out) + 1L]] <- list(name = r, at = at)
  } else if (is.list(x) && !inherits(x, "tfl_unset")) {
    nms <- names(x)
    # (an entry that names its own scope: an analysis row's `params: [a, b]`)
    own <- if (!is.null(nms) && "params" %in% nms && is.character(x[["params"]])) x[["params"]] else character()
    for (i in seq_along(x)) {
      k <- if (!is.null(nms) && nzchar(nms[i])) nms[i] else NA_character_
      if (!is.na(k) && k %in% c("description", "help", "params", skip)) next
      lab <- if (!is.na(k)) k else NULL
      if (is.null(lab) && is.list(x[[i]]) && length(names(x[[i]])) == 1L) lab <- names(x[[i]])
      out <- c(out, .tpl_refs_of(x[[i]], c(at, lab %||% sprintf("[%d]", i)), c(scope, own), skip))
    }
  }
  out
}

# Every `{name}` of a definition that a card, derive, check, data row, analysis row
# or the page writes, with its place; a derive entry that gives its items names
# (`each:`, `pairs:`) is read for its `each:` / `pairs:` list only
.tpl_refs <- function(y, derive = TRUE, skip = character()) {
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
          if (!is.na(kj) && kj %in% skip) next
          out <- c(out, .tpl_refs_of(card[[j]], if (!is.na(kj) && identical(kj, what)) at else c(at, kj %||% sprintf("[%d]", j)), sc, skip))
        }
      }
    } else {
      out <- c(out, .tpl_refs_of(parts, k, skip = skip))
    }
  }
  for (d in if (derive) names(y$derive)) {
    e <- y$derive[[d]]
    if (is.list(e) && any(c("each", "pairs") %in% names(e))) e <- e[intersect(c("each", "pairs"), names(e))]
    out <- c(out, .tpl_refs_of(e, paste0("derive ", d), skip = skip))
  }
  out
}

# The `{name}`s of a template that no param, no derive and no slot of the run gives:
# a data frame of name, at, near
.tpl_undefined_memo <- new.env(parent = emptyenv())
.tpl_undefined <- function(y) {
  have <- c(names(y$params), names(y$derive))
  # (a card's `when:` has its own line, "not a param of the template")
  stats <- tryCatch(as.character(tfl_ard_statistics()$statistic), error = function(e) character())
  # (a function of the template's definition and the statistics: the same
  # for every report on one template, each of which asked it again)
  key <- rlang::hash(list(y, stats))
  hit <- .tpl_undefined_memo[[key]]
  if (!is.null(hit)) return(hit)
  out <- .tpl_undefined_made(y, have, stats)
  if (length(ls(.tpl_undefined_memo)) > 200L) rm(list = ls(.tpl_undefined_memo), envir = .tpl_undefined_memo)
  .tpl_undefined_memo[[key]] <- out
  out
}
.tpl_undefined_made <- function(y, have, stats) {
  hit <- Filter(function(r) !r$name %in% have && !.tpl_slot_name(r$name, stats), .tpl_refs(y, skip = "when"))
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

# The params tflspec's own code reads by their name, with no `{name}` in a card: `value_labels`
# is merged into `labels` (.tr_merge_labels()), `formats` is pruned of the statistics the report
# does not use (.fmtset_std_prune()), in every template that has them.  One list.  (l_records has
# `formats` and no analysis to give them to: the read is all it has.)
.tpl_params_read_by_code <- c("value_labels", "formats")

# The names of params that a template names without `{name}`: a card's `when: {param: value}`,
# a check's `args:`, and a param's `only_with:` / `member_of:` / `passes_to:` / `maps_to:`
.tpl_named_params <- function(y) {
  out <- character()
  walk <- function(x) {
    if (!is.list(x) || inherits(x, "tfl_unset")) return(invisible())
    nm <- names(x)
    if (!is.null(nm)) {
      if (is.list(x[["when"]])) out <<- c(out, names(x[["when"]]))
      if (is.character(x[["args"]]) && !inherits(x[["args"]], "tfl_r")) out <<- c(out, x[["args"]])
    }
    for (e in x) walk(e)
  }
  walk(y[setdiff(names(y), "params")])
  for (p in y$params) {
    if (!is.list(p)) next
    for (k in c("only_with", "member_of", "passes_to", "maps_to")) {
      v <- p[[k]]
      if (is.character(v)) out <- c(out, sub("[.:].*$", "", v))
    }
  }
  unique(out)
}

# The params no card uses: a card, a derive, a check, a data or analysis row or the page
# writes no `{name}` of it (directly or by a derive that is used), no `when:` or `args:`
# names it, and tflspec does not read it by itself
.tpl_unused_params <- function(y) {
  if (!length(y$params)) return(character())
  used <- vapply(.tpl_refs(y, derive = FALSE), `[[`, "", "name")
  # (a param's default or another param's text may name it too: it is then read)
  inner <- lapply(y$params, function(p) if (is.list(p)) .tpl_refs_of(p[setdiff(names(p), c("description", "help", "label", "sample", "columns"))], "p"))
  used <- c(used, unlist(lapply(inner, function(l) vapply(l, `[[`, "", "name"))), .tpl_named_params(y),
            .tpl_params_read_by_code)
  # (a derive that is used makes its own refs used)
  repeat {
    d <- intersect(unique(used), names(y$derive))
    more <- as.character(unlist(lapply(d, function(n) vapply(.tpl_refs_of(y$derive[[n]], n), `[[`, "", "name"))))
    if (!length(setdiff(more, used))) break
    used <- c(used, more)
  }
  setdiff(names(y$params), used)
}

# A param's `step:` (spec 1-8-2, SR0073): the step of the report where a person sets it,
# written and one of .arg_steps (a definition without one would be listed under `analysis`
# with no word).  Nothing is asked about where the param is used.  A data frame of
# name, says (the sentence, without the template).
.tpl_step_problems <- function(y) {
  out <- lapply(names(y$params), function(p) {
    d <- y$params[[p]]
    st <- if (is.list(d) && !is.object(d)) d[["step"]]
    if (inherits(st, "tfl_tagged")) st <- st$value
    st <- as.character(unlist(st))
    say <- if (!length(st)) {
      sprintf("has no `step:`: write `step:` and one of %s (the step where a person sets it).",
              paste(.arg_steps, collapse = ", "))
    } else if (length(st) != 1L || !st %in% .arg_steps) {
      sprintf("has `step: %s`: it is one of %s.", paste(st, collapse = ", "), paste(.arg_steps, collapse = ", "))
    }
    if (!is.null(say)) data.frame(name = p, says = say, stringsAsFactors = FALSE)
  })
  do.call(rbind, c(list(data.frame(name = character(), says = character())), out))
}

# tfl_check_spec(): the params of each template of the study's series folder, once for the
# template: an error for a `step:` that is missing or no step (SR0073), a note for one that
# nothing uses (spec 1-8-2-2, SR1537: params are the template designer's to give, so it is
# no error)
.check_template_param_rows <- function(dir) {
  sd <- .study_path("series", dir)
  rows <- list(.check_rows())
  for (f in if (dir.exists(sd)) list.files(sd, "[.]ya?ml$", recursive = TRUE, full.names = TRUE)) {
    if (basename(dirname(f)) != "templates") next
    nm <- paste0(basename(dirname(dirname(f))), "/", sub("[.]ya?ml$", "", basename(f)))
    y <- tryCatch(.tpl_def(nm, dir), error = function(e) NULL)
    if (is.null(y)) next
    st <- .tpl_step_problems(y)
    if (nrow(st)) {
      rows[[length(rows) + 1L]] <- .check_rows(
        output_id = NA_character_, part = "file", item = paste0(basename(f), ": ", st$name), level = "error",
        message = sprintf("`%s`: the param `%s` %s", nm, st$name, st$says))
    }
    un <- .tpl_unused_params(y)
    if (length(un)) {
      rows[[length(rows) + 1L]] <- .check_rows(
        output_id = NA_character_, part = "file", item = paste0(basename(f), ": ", un), level = "note",
        message = sprintf(paste0("`%s`: the param `%s` is used by no card, derive, check or row of the template, ",
                                 "and tflspec does not read it by itself: giving it changes nothing."), un, un))
    }
  }
  do.call(rbind, rows)
}
