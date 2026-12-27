# SR1393 (K32), SR1394 (K33), chapter 5-11: a template report's own data rows
# and what the template's analyses read (the static check, no data read).
# K34 (SR1395, an analysis reads a row that is in neither the template nor the
# report) is .tpl_dangling_rows() in R/tpl_chain.R.
#
#  K32  a data row the report adds that nothing reads: no analysis (`data:`,
#       `denominator:`), no other data row (`from`, `subjects_in`, `join`),
#       and no code (`then`, a condition, a template argument, a card, a
#       figure's code: any text that names its id).  A listing's rows are
#       its own, and a row of the template's id the report only replaces is
#       not an added row.
#  K33  the report gives only some of the template's analyses another `data:`,
#       so analyses of one template read different records: the rows are told
#       apart by their dataset and the conditions along their `from` chain
#       (`then` steps and added columns do not change the records), so that
#       a template's own second row (f_km's adtte_cmp, from adtte_sub) is no
#       difference, and neither is an analysis of the report's own.
#  K35  (SR1396) an analysis of the template moved to a row that lacks a
#       step (`then:`) which the template's row, or a row on its way, has:
#       the steps are compared by the functions they call (an argument the
#       user set on purpose is no difference); no alarm when the new row is
#       made `from` the template's row or writes the same functions itself.

# The strings of a value, any depth (a tfl_r is its text)
.dr_strings <- function(x) {
  if (is.null(x)) return(character())
  if (is.list(x)) return(unlist(lapply(x, .dr_strings), use.names = FALSE) %||% character())
  if (is.character(x)) return(x[!is.na(x)])
  character()
}

# The rows of a resolved report's data as a list of rows (ARD's `analysis_data`)
.dr_rows <- function(out) {
  rows <- out$ard$analysis_data
  if (!is.list(rows) || !is.null(names(rows))) return(list())
  Filter(function(r) is.list(r) && length(r[["id"]]) == 1L, rows)
}

.dr_ids <- function(rows) vapply(rows, function(r) as.character(r[["id"]]), "")

# The analyses (a list of maps with an id) of a resolved report
.dr_analyses <- function(out) {
  an <- out$ard$analyses
  if (!is.list(an) || !is.null(names(an))) return(list())
  Filter(function(a) is.list(a) && length(a[["id"]]) == 1L, an)
}

# A condition as its conjuncts, in one spelling (parsed and written again);
# the text itself when it does not parse
.dr_cond <- function(w) {
  w <- .dr_strings(w)
  w <- w[nzchar(trimws(w))]
  parts <- function(e) {
    if (is.call(e) && identical(e[[1L]], as.name("&"))) c(parts(e[[2L]]), parts(e[[3L]])) else paste(deparse(e), collapse = " ")
  }
  sort(unique(unlist(lapply(w, function(t) {
    e <- tryCatch(parse(text = t, keep.source = FALSE), error = function(err) NULL)
    if (is.null(e) || length(e) != 1L) trimws(t) else parts(e[[1L]])
  }))))
}

# The records a row (or a dataset, when `id` is no row) reads: its dataset
# at the end of its `from` chain, the conditions on the way, its population
# and the records its `subjects_in` keeps; NULL when not known (a row's own
# `code`, a loop)
.dr_sig <- function(id, rows, seen = character()) {
  ids <- .dr_ids(rows)
  k <- match(id, ids)
  if (is.na(k)) return(list(root = toupper(id), where = character(), pop = NA_character_, subj = NA_character_))
  if (id %in% seen) return(NULL)
  r <- rows[[k]]
  if (length(.dr_strings(r[["code"]]))) return(NULL)
  from <- .dr_strings(r[["from"]])
  base <- if (length(from) == 1L) .dr_sig(from, rows, c(seen, id)) else NULL
  if (is.null(base)) return(NULL)
  pop <- .dr_strings(r[["population"]])
  si <- .dr_strings(r[["subjects_in"]])
  subj <- if (length(si) == 1L) {
    s <- .dr_sig(si, rows, c(seen, id))
    if (is.null(s)) return(NULL)
    paste(s$root, paste(s$where, collapse = "&"), s$pop, s$subj)
  } else base$subj
  list(root = base$root, where = sort(unique(c(base$where, .dr_cond(r[["where"]])))),
       pop = if (length(pop) == 1L) pop else base$pop, subj = subj)
}

# The functions a text calls (`pkg::fn` as written; no operators), in order
.dr_calls <- function(txt) {
  out <- character()
  walk <- function(e) {
    if (is.call(e)) {
      h <- e[[1L]]
      nm <- if (is.name(h)) as.character(h) else if (is.call(h) && is.name(h[[1L]]) && as.character(h[[1L]]) %in% c("::", ":::")) paste(deparse(h), collapse = "") else NA_character_
      if (!is.na(nm) && grepl("^[A-Za-z.][A-Za-z0-9._:]*$", nm)) out <<- c(out, nm)
      if (is.call(h) && is.na(nm)) walk(h)
      for (a in as.list(e)[-1L]) if (!missing(a)) walk(a)
    }
  }
  for (t in txt) {
    e <- tryCatch(parse(text = t, keep.source = FALSE), error = function(err) NULL)
    for (x in as.list(e)) walk(x)
  }
  unique(out)
}

# The helpers a step may call that return the data as they are (they check or
# say something): a row without them gives the same numbers, no lacking step
.dr_check_only <- c("tfl_check_groups", "tfl_check_ref", "say_no_records")

# The steps (`then`) of a row and the rows on its way (`from`) as a list of
# function name -> the row that has it; NULL when a row's own `code` makes it unknown
.dr_steps <- function(id, rows, seen = character()) {
  k <- match(id, .dr_ids(rows))
  if (is.na(k) || id %in% seen) return(list())
  r <- rows[[k]]
  if (length(.dr_strings(r[["code"]]))) return(NULL)
  up <- .dr_steps(if (length(.dr_strings(r[["from"]])) == 1L) .dr_strings(r[["from"]]) else "", rows, c(seen, id))
  if (is.null(up)) return(NULL)
  own <- setdiff(.dr_calls(.dr_strings(r[["then"]])), c(.dr_check_only, paste0("tflspec::", .dr_check_only)))
  c(stats::setNames(as.list(rep(id, length(own))), own), up[setdiff(names(up), own)])
}

# The rows on the way of a row (itself first)
.dr_way <- function(id, rows, seen = character()) {
  k <- match(id, .dr_ids(rows))
  if (is.na(k) || id %in% seen) return(character())
  f <- .dr_strings(rows[[k]][["from"]])
  c(id, if (length(f) == 1L) .dr_way(f, rows, c(seen, id)))
}

# The rows the report adds and the analyses it changes, as one list:
# `rt` the report folded with its template alone (.report_fold_series_tpl()
# of the report without its own `data:` and `analysis:`), `res` the report
# folded
.dr_template_alone <- function(o, study) {
  # (a figure's rows are its `data:`, a table's its ARD's `analysis_data`)
  o$data <- NULL
  if (is.list(o$ard)) o$ard[c("analyses", "analysis_data")] <- NULL
  tryCatch(.report_fold_series_tpl(o, study), error = function(e) NULL)
}

.tpl_data_row_rows <- function(o, res, study, id, template) {
  rt <- .dr_template_alone(o, study)
  if (is.null(rt) || !is.list(res)) return(.check_rows())
  rows <- .dr_rows(res)
  rows_t <- .dr_rows(rt)
  if (!length(rows)) return(.check_rows())
  out <- list(.check_rows())
  # K32: a row the report adds that nothing reads
  # (an analysis that reads a row nobody has says K34's error; a row beside it is not looked at)
  dangling <- any(vapply(.dr_analyses(res), function(a) {
    d <- .dr_strings(a[["data"]])
    length(d) == 1L && !grepl("{", d, fixed = TRUE) && !d %in% .dr_ids(rows)
  }, NA))
  # (a report whose template has no rows, a style: its definition is all its own, and its
  # content may draw from a row without naming it, as km_curves() does: nothing is "added")
  if (!dangling && length(rows_t) && !identical(as.character(o$kind %||% "")[1L], "listing")) {
    own <- c(if (is.list(o$data) && is.null(names(o$data))) o$data, o$ard$analysis_data)
    own <- Filter(function(r) is.list(r) && length(r[["id"]]) == 1L, own)
    for (nm in setdiff(.dr_ids(own), .dr_ids(rows_t))) {
      others <- Filter(function(r) !identical(as.character(r[["id"]]), nm), rows)
      txt <- paste(c(.dr_strings(lapply(res$ard$analyses, identity)), .dr_strings(others),
                     .dr_strings(res$content), .dr_strings(if (!is.null(names(res$data))) res$data),
                     .dr_strings(o$template),
                     .dr_strings(attr(res, "args"))), collapse = "\n")
      if (grepl(paste0("(?<![A-Za-z0-9_.])", gsub("([.])", "\\\\\\1", nm), "(?![A-Za-z0-9_])"), txt, perl = TRUE)) next
      out[[length(out) + 1L]] <- .check_rows(
        rule = "K32",
        output_id = id, part = "template", item = paste0("data: ", nm), level = "warning",
        message = sprintf(paste0("the data row `%s` that the report adds is read by no analysis, no other data row ",
                                 "and no code. Make an analysis read it (`data: %s` in the analysis); to add only a ",
                                 "condition to the template's rows, give the template's argument `where`."), nm, nm))
    }
  }
  # K33: only some of the template's analyses moved to another row
  an <- .dr_analyses(res)
  an_t <- .dr_analyses(rt)
  read <- function(l) stats::setNames(vapply(l, function(a) paste(.dr_strings(a[["data"]]), collapse = ""), ""),
                                      vapply(l, function(a) as.character(a[["id"]]), ""))
  d_e <- read(an)
  d_t <- read(an_t)
  both <- intersect(names(d_t)[nzchar(d_t)], names(d_e)[nzchar(d_e)])
  moved <- both[d_e[both] != d_t[both]]
  kept <- setdiff(both, moved)
  if (length(moved) && length(kept)) {
    sig <- lapply(stats::setNames(both, both), function(a) .dr_sig(d_e[[a]], rows))
    if (!any(vapply(sig, is.null, NA))) {
      # (the same dataset: a move to another dataset's records is another analysis, as a header N's subjects)
      differ <- any(vapply(moved, function(m) any(vapply(kept, function(k) {
        identical(sig[[m]]$root, sig[[k]]$root) && !identical(sig[[m]], sig[[k]])
      }, NA)), NA))
      if (differ) {
        by_row <- split(both, d_e[both])
        says <- vapply(names(by_row), function(r) sprintf("%s read%s `%s`", paste(by_row[[r]], collapse = ", "),
                                                         if (length(by_row[[r]]) == 1L) "s" else "", r), "")
        out[[length(out) + 1L]] <- .check_rows(
        rule = "K33",
          output_id = id, part = "template", item = paste0("analysis: ", paste(moved, collapse = ", "), ": data"),
          level = "warning",
          message = sprintf(paste0("the report gives only some of %s's analyses another `data:`, so they read ",
                                   "different records: %s. Give each analysis of the template the row you mean ",
                                   "(`data:` in `analysis:`), or, to add a condition to all of them, give the ",
                                   "template's argument `where`."), template, paste(says, collapse = "; ")))
      }
    }
  }
  # K35: an analysis moved to a row that lacks a step of the template's row
  for (a in moved) {
    from_row <- d_t[[a]]
    to_row <- d_e[[a]]
    if (!to_row %in% .dr_ids(rows) || !from_row %in% .dr_ids(rows_t)) next
    if (from_row %in% .dr_way(to_row, rows)) next
    st_t <- .dr_steps(from_row, rows_t)
    st_e <- .dr_steps(to_row, rows)
    if (is.null(st_t) || is.null(st_e)) next
    lack <- setdiff(names(st_t), names(st_e))
    if (!length(lack)) next
    # (the steps as written, of each row that has a lacking one)
    holders <- unique(unlist(st_t[lack]))
    text <- function(r) gsub("\\s+", " ", trimws(paste(.dr_strings(rows_t[[match(r, .dr_ids(rows_t))]][["then"]]), collapse = " ")))
    says <- paste0("`", vapply(holders, text, ""), "`", if (length(holders) > 1L) paste0(" (in `", holders, "`)"))
    out[[length(out) + 1L]] <- .check_rows(
        rule = "K35",
      output_id = id, part = "template", item = paste0("analysis: ", a, ": data"), level = "warning",
      message = sprintf(paste0("in the template %s reads `%s`, whose %s %s; the report moved it to `%s`, which has no such step: ",
                               "write it under `%s`'s `then:`, or make the row `from: %s`."),
                        a, from_row, if (length(holders) > 1L) "steps are" else "step is",
                        paste(says, collapse = " and "), to_row, to_row, from_row))
  }
  out[[length(out) + 1L]] <- .then_twice_rows(res, id)
  do.call(rbind, out)
}

# SR1553: a step of a report's data `then:` that is the same R as a step of
# the template's, after the template's `{...}` are filled, runs twice (the
# program is made as written).  The resolved `then:` holds each owner's piece
# under a comment line (`# the report's step`, `# step of the template
# <name>`).  A piece is read as a pipe of single steps; a template's step, or
# its steps one after the other in the same order, found anywhere in the pipe
# of an earlier piece is named, once, with its owner.  Steps are compared as R
# (layout and comments do not count): `filter(X)` against `filter(Y)` is no
# match.  No warning for a step equal before the filling (the resolver counts
# it once) nor for a step repeated inside one piece.

# The single steps of a pipe (`a() |> b(x) |> c()`) as R, by the pipes outside
# every bracket; a trailing `|>` is allowed.  NULL when it does not parse.
.pipe_steps <- function(code) {
  pd <- tryCatch(utils::getParseData(parse(text = code, keep.source = TRUE)), error = function(e) NULL)
  trail <- FALSE
  if (is.null(pd)) {
    pd <- tryCatch(utils::getParseData(parse(text = paste0(code, "\nidentity()"), keep.source = TRUE)), error = function(e) NULL)
    trail <- TRUE
  }
  if (is.null(pd)) return(NULL)
  pd <- pd[pd$terminal & pd$token != "COMMENT", , drop = FALSE]
  pd <- pd[order(pd$line1, pd$col1), , drop = FALSE]
  if (trail && nrow(pd) >= 3L) pd <- pd[seq_len(nrow(pd) - 3L), , drop = FALSE]
  steps <- list()
  cur <- character()
  depth <- 0L
  for (i in seq_len(nrow(pd))) {
    tk <- pd$token[i]
    # (`[[` is one token, its end two `]`)
    if (tk == "LBB") depth <- depth + 2L
    if (tk %in% c("'('", "'['", "'{'")) depth <- depth + 1L
    if (tk %in% c("')'", "']'", "'}'")) depth <- depth - 1L
    if (tk == "PIPE" && depth == 0L) {
      steps[[length(steps) + 1L]] <- cur
      cur <- character()
    } else {
      cur <- c(cur, pd$text[i])
    }
  }
  if (length(cur)) steps[[length(steps) + 1L]] <- cur
  out <- lapply(steps, function(tx) tryCatch(str2lang(paste(tx, collapse = " ")), error = function(e) NULL))
  if (!length(out) || any(vapply(out, is.null, NA))) return(NULL)
  out
}

# The helpers whose step only checks the data: twice is the same as once
.then_check_calls <- c(.dr_check_only, paste0("tflspec::", .dr_check_only), "tfl_check_values", "tflspec::tfl_check_values")

# Is the run of steps `x` somewhere, in order and next to each other, in `y`?
.steps_within <- function(x, y) {
  n <- length(x)
  if (!n || length(y) < n) return(FALSE)
  any(vapply(seq_len(length(y) - n + 1L), function(i) all(vapply(seq_len(n), function(j) identical(x[[j]], y[[i + j - 1L]]), NA)), NA))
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

.then_twice_rows <- function(res, id) {
  rows <- c(.dr_rows(res), if (is.list(res$data) && is.null(names(res$data))) Filter(function(r) is.list(r) && length(r[["id"]]) == 1L, res$data))
  out <- list(.check_rows())
  for (r in rows) {
    th <- r[["then"]]
    if (is.null(th) || !is.character(th)) next
    th <- as.character(unclass(th))[1L]
    if (!grepl("# step of the template ", th, fixed = TRUE)) next
    pc <- .then_pieces(th)
    if (length(pc) < 2L) next
    steps <- lapply(pc, function(z) .pipe_steps(z$code))
    twice <- rep(FALSE, length(pc))
    for (k in seq_along(pc)[-1L]) {
      if (!pc[[k]]$template || is.null(steps[[k]])) next
      # (a step that only checks the data -- the template's own check written out again -- costs nothing twice)
      heads <- vapply(steps[[k]], function(e) if (is.call(e)) paste(deparse(e[[1L]]), collapse = "") else "", "")
      if (all(heads %in% .then_check_calls)) next
      twice[k] <- any(vapply(seq_len(k - 1L), function(j) !is.null(steps[[j]]) && .steps_within(steps[[k]], steps[[j]]), NA))
    }
    for (k in which(twice)) {
      owner <- sub("^# step of the template ", "", pc[[k]]$header)
      step <- gsub("\\s+", " ", trimws(sub("[[:space:]]*[|]>[[:space:]]*$", "", pc[[k]]$code)))
      out[[length(out) + 1L]] <- .check_rows(
        rule = "K40",
        output_id = id, part = "template", item = paste0("data: ", as.character(r[["id"]]), ": then"), level = "warning",
        message = sprintf(paste0("the report's `then:` of the data row `%s` has the step of the template %s, `%s`, written out: it runs twice ",
                                 "(the program is made as written). Take it out of the report's `then:`, or leave it if it is meant twice."),
                          as.character(r[["id"]]), owner, step))
    }
  }
  do.call(rbind, out)
}
