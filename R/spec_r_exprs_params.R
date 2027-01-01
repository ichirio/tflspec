# The fields of the data and analysis rows that name columns, data sets,
# analysis sets or a row (and of data.yml's rows), as rows of
# tfl_spec_r_exprs() (kind `column`): the text of each name, with its parse
# as names (an id: as a text) -- or, when the text is no plain name (a call,
# a function written in place), `expr` NULL and an `error` that says what
# may stand there, so that a caller fails closed.
# Knowledge, not a judgment: a person's own SPEC may keep a column selection
# there; a check of an AI's draft refuses (R/field_text.R has the kinds).

# The texts of a field, but the `!r` ones (R, read as R at their place)
.r_exprs_plain_texts <- function(v) {
  if (inherits(v, "tfl_r")) return(character())
  if (is.list(v)) v <- Filter(function(z) !inherits(z, "tfl_r"), v)
  .r_exprs_texts(v)
}

# The keys a file writes for a column of the grammar (.ard_row_kinds())
# under another name
.r_exprs_keys <- list(analyses = c(id = "analysis_id", population = "population_id",
                                   analysis_ids = "analysis_id"),
                      analysis_data = c(population = "population_id"),
                      populations = c(id = "population_id"), records = c(id = "record_id"))

# The columns of words or R that hold names: each takes a text of the field
# and gives its names
.r_exprs_held <- list(
  subjects_in = function(t) setdiff(t, "none"),
  denominator = function(t) {
    num <- .den_numbers(t)
    if (t %in% .den_words || (!is.null(num) && !anyNA(num))) character() else t
  },
  add = function(t) .split_bar(t),
  params = function(t) .split_bar(t),
  arrange = function(t) .arrange_reads(.split_bar(t)),
  join = function(t) {
    if (!startsWith(t, "join(")) return(t)
    unlist(lapply(.join_parts(t), function(j) if (is.null(j)) t else c(j$data, j$vars, names(j$vars), j$by)),
           use.names = FALSE)
  },
  missing_under = function(t) {
    unlist(lapply(.split_bar(t), function(p) {
      m <- regmatches(p, regexec("^([^=]*)=([^:]*):", p))[[1L]]
      if (length(m)) trimws(m[-1L]) else p
    }))
  },
  analysis_per = function(t) {
    p <- .split_bar(t)
    setdiff(p[!grepl("^(level|ids):", p)], "level")
  })

.r_exprs_column_rows <- function(x, id) {
  rows <- list(.r_exprs_rows())
  one <- function(part, key, f, texts, kind) {
    for (t in texts) {
      parts <- if (kind == "held") .r_exprs_held[[f]](trimws(t)) else
        if (kind == "names") trimws(strsplit(t, "|", fixed = TRUE)[[1L]]) else trimws(t)
      parts <- parts[nzchar(parts)]
      if (identical(f, "by")) parts <- setdiff(parts, "(none)")
      if (!length(parts)) next
      ok <- grepl(if (kind == "id") .fld_rx_id else .fld_rx_name, parts)
      item <- paste(c(part, key, f), collapse = "$")
      rows[[length(rows) + 1L]] <<- if (all(ok)) {
        # (an id is no object of the program by itself: a text)
        .r_exprs_rows(id, part, item, "column", t, expr = lapply(parts, if (kind == "id") identity else as.name))
      } else {
        .r_exprs_rows(id, part, item, "column", t, error = sprintf(
          paste("`%s` holds `%s`, and only %s may stand there; R is written as `!r` where a field takes R (a column selection: `!r starts_with(\"AE\")`)"),
          f, gsub("\\s+", " ", t),
          switch(kind,
                 names = "plain column names (letters, digits, `.` and `_`), several joined by `|`",
                 id = "a name made of letters, digits, `.`, `_` and `-`",
                 "a plain name (letters, digits, `.` and `_`)")))
      }
    }
  }
  # the keys of a sheet's rows that hold names, by the grammar: `name` and
  # `new_id` are rows of the kind `object` already, `output_id` is no key
  cols <- function(sheet) {
    k <- .ard_row_kinds(sheet)
    also <- .r_exprs_keys[[sheet]]
    k[names(also)] <- k[also]
    k[intersect(names(k), names(.r_exprs_held))] <- "held"
    k[k %in% c("name", "names", "id", "held") & !names(k) %in% c("output_id", "name", "new_id")]
  }
  scan_list <- function(entries, part, sheet, under = NULL) {
    if (!is.list(entries) || !length(entries) || !is.null(names(entries))) return(invisible())
    kinds <- cols(sheet)
    for (i in seq_along(entries)) {
      e <- entries[[i]]
      if (!is.list(e) || inherits(e, "tfl_r")) next
      key <- if (!is.null(under)) c(under, i) else
        as.character(unlist(e$id %||% e$analysis_id %||% e$data_id %||% (if (sheet == "datasets") e$dataset) %||% i))[1L]
      for (f in intersect(names(e), names(kinds))) one(part, key, f, .r_exprs_plain_texts(e[[f]]), kinds[[f]])
      # (the rows one analysis has of its own: `ards: [{by: ...}]`, `conditions:`)
      if (identical(sheet, "analyses")) for (s in .ard_open_sheets) scan_list(e[[s]], part, s, c(key, s))
    }
  }
  scan_frame <- function(d, part, sheet, idcol) {
    if (!is.data.frame(d) || !nrow(d)) return(invisible())
    kinds <- cols(sheet)
    for (i in seq_len(nrow(d))) {
      key <- as.character(d[[idcol]][i] %||% i)
      for (f in intersect(names(d), names(kinds))) one(part, key, f, .r_exprs_plain_texts(d[[f]][i]), kinds[[f]])
    }
  }
  # (the study's data.yml: `x` its value, `id` NA)
  if (is.na(id)) {
    for (s in c("populations", "records", "datasets")) scan_list(x[[s]], paste0(.study_file("data"), ": ", s), s)
    out <- do.call(rbind, rows)
    out$part <- rep("study", nrow(out))
    return(out)
  }
  # (a report as it is read: its rows in `ard`; as its YAML reads: `analysis:` and `data:`)
  rows_of <- function(raw, read, part, sheet, idcol) {
    v <- if (is.list(raw) && is.null(names(raw))) raw else if (is.list(x$ard)) x$ard[[read]]
    if (is.data.frame(v)) scan_frame(v, part, sheet, idcol) else scan_list(v, part, sheet)
  }
  rows_of(x$analysis, "analyses", "analysis", "analyses", "analysis_id")
  for (s in .ard_open_sheets) {
    v <- if (is.list(x$ard)) x$ard[[s]]
    if (is.data.frame(v)) scan_frame(v, "analysis", s, "analysis_id") else scan_list(v, "analysis", s, s)
  }
  rows_of(x$data, "analysis_data", "data", "analysis_data", "data_id")
  do.call(rbind, rows)
}

# A report's rows as its template makes it (tfl_resolve_output(), which
# evaluates nothing): what a template takes from its arguments lands in its
# own R texts, and is read at the place it lands.  The rows `written` (the
# report as written) are not given twice.  A report that cannot be resolved
# is a row of its own, so a caller fails closed.
.r_exprs_resolved <- function(o, id, study, study_dir, methods, written) {
  st <- if (inherits(study, "tfl_study_spec")) study else if (!is.null(study_dir)) {
    tryCatch(tfl_read_study_spec(study_dir), error = function(e) e)
  }
  if (is.null(st) || inherits(st, "error")) {
    return(.r_exprs_rows(id, "file", id, "unreadable", error = paste(
      "the report could not be read as its template makes it: the study is needed",
      if (inherits(st, "error")) .ai_one_line(conditionMessage(st)) else "(none given)")))
  }
  res <- tryCatch(tfl_resolve_output(o, st), error = function(e) e)
  if (inherits(res, "error")) {
    return(.r_exprs_rows(id, "file", id, "unreadable", error = paste(
      "the report could not be resolved:", .ai_one_line(conditionMessage(res)))))
  }
  r <- tryCatch(.r_exprs_report(res, id, study_dir, methods), error = function(e) {
    .r_exprs_rows(id, "file", id, "unreadable", error = paste(
      "the R of the resolved report could not be read:", .ai_one_line(conditionMessage(e))))
  })
  seen <- paste(written$item, written$kind, written$text, written$error, sep = "\r")
  r <- r[!paste(r$item, r$kind, r$text, r$error, sep = "\r") %in% seen, , drop = FALSE]
  # (the template's own functions are the template's: a call of one stands as
  # `c()` of its arguments, so that what is given to it is read and it is not)
  own <- .r_exprs_tpl_fns(o, study_dir)
  # (a function written in place and called is read through, whoever gave it)
  if (nrow(r)) r$expr <- lapply(r$expr, .r_exprs_neutral, own = own)
  # (the names of the template's own cards stand as the template wrote them)
  if (length(own) && nrow(r)) r <- r[!(r$kind %in% "name" & r$text %in% own), , drop = FALSE]
  r
}

# The names of the functions the report's template (and what it extends) writes
# in its own text
.r_exprs_tpl_fns <- function(o, study_dir) {
  nm <- tryCatch(as.character(unlist(unclass(o)$template$name))[1L], error = function(e) NA_character_)
  def <- .r_exprs_tpl_def(nm, study_dir)
  if (is.null(def)) return(character())
  # (its params' words -- label, help -- say nothing: their defaults do)
  dflt <- lapply(def$params, function(p) if (is.list(p)) p$default)
  def$params <- NULL
  def$label <- NULL
  txt <- unlist(c(unclass(def), dflt), use.names = FALSE)
  txt <- as.character(txt[vapply(txt, is.character, NA)])
  m <- unlist(regmatches(txt, gregexpr("[A-Za-z.][A-Za-z0-9._]*(::[A-Za-z.][A-Za-z0-9._]*)?(?=\\()", txt, perl = TRUE)))
  # (and a `pkg::name` it writes as a value)
  v <- unlist(regmatches(txt, gregexpr("[A-Za-z][A-Za-z0-9.]*::[A-Za-z.][A-Za-z0-9._]*", txt, perl = TRUE)))
  # (and its cards: a figure's `- theme_tfl:` is a call of that name)
  keys <- function(x) if (is.list(x) && !is.object(x)) c(names(x), unlist(lapply(x, keys), use.names = FALSE))
  k <- keys(def)
  k <- k[!is.na(k) & grepl("^[A-Za-z.][A-Za-z0-9._]*$", k)]
  # (and a function of base handed on by name: `Filter(nzchar, x)`)
  b <- unlist(regmatches(txt, gregexpr("(?<=[(,])\\s*[A-Za-z.][A-Za-z0-9._]*(?=\\s*[,)])", txt, perl = TRUE)))
  b <- unique(trimws(b))
  b <- b[vapply(b, function(z) exists(z, envir = baseenv(), mode = "function", inherits = FALSE), NA)]
  unique(c(m, v, k, b))
}

# `e` with each call of a function in `own` as `c()` of its arguments
.r_exprs_neutral <- function(e, own) {
  if (is.null(e)) return(NULL)
  if (is.list(e) && !is.call(e)) {
    for (k in seq_along(e)) if (is.call(e[[k]]) || is.list(e[[k]])) e[[k]] <- .r_exprs_neutral(e[[k]], own)
    return(e)
  }
  if (!is.call(e)) return(e)
  if (identical(e[[1L]], as.name("::")) && length(e) == 3L &&
      paste0(as.character(e[[2L]]), "::", as.character(e[[3L]])) %in% own) return(0)
  h <- e[[1L]]
  # (a function written in place and called, `(\(d) body)(x)`: the body and the
  # arguments are read, as `c(body, x)`)
  if (is.call(h) && identical(h[[1L]], as.name("(")) && length(h) == 2L && is.call(h[[2L]]) &&
      identical(h[[2L]][[1L]], as.name("function")) && length(h[[2L]]) >= 3L) {
    e <- as.call(c(list(as.name("c"), h[[2L]][[3L]]), as.list(e)[-1L]))
    return(.r_exprs_neutral(e, own))
  }
  nm <- if (is.name(h)) as.character(h) else if (is.call(h) && length(h) == 3L &&
    identical(h[[1L]], as.name("::"))) paste0(as.character(h[[2L]]), "::", as.character(h[[3L]])) else ""
  for (i in seq_along(e)[-1L]) {
    # (only a call or a list has calls to change; an empty argument stays; an
    # assigned NULL would delete the element)
    if (identical(e[[i]], quote(expr = ))) next
    a <- e[[i]]
    if (is.call(a) || (is.list(a) && length(a))) {
      v <- .r_exprs_neutral(a, own)
      if (!is.null(v)) e[[i]] <- v
    } else if (is.name(a) && as.character(a) %in% own) {
      # (the template's own function handed on by name, `Filter(nzchar, x)`)
      e[[i]] <- 0
    }
  }
  if (nzchar(nm) && nm %in% own) e[[1L]] <- as.name("c")
  e
}

# The arguments a report gives its template, by the kind the template declares
# for each: a number, a yes/no or a choice is that (a value of another kind is a
# row of kind `param` with the kind named); every other argument's text (a
# string, a list or map of them, a column, one without a declared kind) may reach
# a template's own R)
.r_exprs_param_rows <- function(x, id, study_dir) {
  tp <- x$template
  if (!is.list(tp) || inherits(tp, "tfl_r")) return(.r_exprs_rows())
  args <- if (is.list(tp$args)) tp$args else tp[setdiff(names(tp), c("name", "args", "extends"))]
  if (!length(args) || is.null(names(args))) return(.r_exprs_rows())
  nm <- tryCatch(as.character(unlist(tp$name))[1L], error = function(e) NA_character_)
  # (a template not found: its arguments are texts, as no kind is declared; the
  # resolved read says when the report cannot be made)
  def <- .r_exprs_tpl_def(nm, study_dir)
  rows <- list(.r_exprs_rows())
  # (the params the template's text reads into R, placed or not: judged as R always)
  reaches <- .r_exprs_tpl_reaches(nm, study_dir, def)
  for (k in names(args)) {
    v <- args[[k]]
    if (inherits(v, "tfl_r") || is.null(v)) next
    ty <- if (is.list(def$params[[k]])) def$params[[k]]$type
    ty <- if (is.character(ty) && length(ty) == 1L) ty else ""
    item <- paste(c("template", "args", k), collapse = "$")
    texts <- .r_exprs_texts(v)
    if (is.list(v)) {
      # (a map's or a list's values, each a text)
      # (and its names: a map's keys are text too)
      nms <- function(z) if (is.list(z)) c(names(z), unlist(lapply(z, nms), use.names = FALSE))
      texts <- c(.r_exprs_texts(unlist(v, use.names = FALSE)), .r_exprs_texts(nms(v)))
    }
    if (!length(texts)) next
    bad <- function(what) .r_exprs_rows(id, "template", item, "param", paste(texts, collapse = ", "),
      error = sprintf("`%s` takes %s; got `%s`", k, what, paste(texts, collapse = ", ")))
    if (ty %in% c("number", "integer") && !is.list(v)) {
      if (anyNA(suppressWarnings(as.numeric(texts)))) rows[[length(rows) + 1L]] <- bad("a number")
    } else if (ty %in% c("logical", "boolean") && !is.list(v)) {
      if (!all(tolower(texts) %in% c("true", "false", "yes", "no", "t", "f"))) {
        rows[[length(rows) + 1L]] <- bad("TRUE or FALSE")
      }
    } else if (grepl("^enum\\[[^]]*\\]$", ty) && !is.list(v)) {
      ch <- strsplit(sub("\\]$", "", sub("^enum\\[", "", ty)), "|", fixed = TRUE)[[1L]]
      if (!all(texts %in% ch)) rows[[length(rows) + 1L]] <- bad(paste("one of", paste(ch, collapse = ", ")))
    } else if (grepl("^rows<", ty) && is.list(v) && !identical(ty, "r")) {
      # (rows of columns: a column is R when the template's param of that name stands in R)
      cells <- list(r = character(), plain = character())
      for (row in v) {
        if (!is.list(row)) { cells$plain <- c(cells$plain, .r_exprs_texts(unlist(row, use.names = FALSE))); next }
        for (cn in names(row)) {
          tx <- .r_exprs_texts(unlist(row[[cn]], use.names = FALSE))
          if (cn %in% reaches || inherits(row[[cn]], "tfl_r")) cells$r <- c(cells$r, tx) else cells$plain <- c(cells$plain, tx)
        }
      }
      for (t in cells$r) {
        rows[[length(rows) + 1L]] <- .r_exprs_leaf_row(list(text = t, kinds = "code", tagged = FALSE), id, "template", item)
      }
      if (length(cells$plain)) rows[[length(rows) + 1L]] <- .r_exprs_rows(id, "template", rep(item, length(cells$plain)), "plain", cells$plain)
    } else if (identical(ty, "r") || k %in% reaches) {
      # (R: parsed as R, where the template puts it)
      for (t in texts) {
        rows[[length(rows) + 1L]] <- .r_exprs_leaf_row(list(text = t, kinds = "code", tagged = FALSE),
                                                        id, "template", item)
      }
    } else {
      # (a string, a list or map of them, a column, one with no kind: text of
      # the report, listed so that none is forgotten; where the template puts it
      # into its R the resolved read has it as R)
      rows[[length(rows) + 1L]] <- .r_exprs_rows(id, "template", rep(item, length(texts)), "plain", texts)
    }
  }
  do.call(rbind, rows)
}

# The report's template as defined: the study's series, else the one the package ships
.r_exprs_tpl_def <- function(nm, study_dir) {
  if (is.na(nm)) return(NULL)
  tryCatch(.tpl_def(nm, study_dir), error = function(e) {
    tryCatch(.tpl_def(nm), error = function(e2) NULL)
  })
}

# The names that reach R in a template's text: a `{name}` in any `!r` text of the
# template or of any template it extends (placed or not, under any `when:`), and
# through a derived name that reaches R, the names its operation reads.  A reading
# of the text; nothing is resolved.
.r_exprs_tpl_reaches <- function(nm, study_dir, def = NULL) {
  srcs <- list(def)
  seen <- character()
  todo <- nm
  while (length(todo) && length(seen) < 40L) {
    t <- todo[[1L]]; todo <- todo[-1L]
    if (is.na(t) || t %in% seen) next
    seen <- c(seen, t)
    f <- tryCatch(.template_file(t, study_dir), error = function(e) NULL)
    if (is.null(f) || !file.exists(f)) next
    y <- tryCatch(.yaml_read_spec(f, handlers = .yaml_handlers()), error = function(e) NULL)
    if (!is.list(y)) next
    srcs[[length(srcs) + 1L]] <- y
    ex <- as.character(unlist(y$extends))
    if (length(ex)) todo <- c(todo, ifelse(grepl("/", ex, fixed = TRUE), ex, paste0(sub("/.*$", "", t), "/", ex)))
  }
  .tpl_reach_core(srcs)
}

# The names that reach R in definitions (the template's and what it extends,
# as lists): a `{name}` that stands, outside quotes, in an R text -- a `!r`, or
# a field of R of a data or analysis row or of a card -- and, through a derived
# name that reaches R, the names that derived value is made of.  A `{name}` in
# quotes ("{empty_text}") is a text: the filling holds it by escaping what is
# in it (.r_text_escape()).
# Made from the definitions alone, asked for each report on them: kept.
.tpl_reach_core <- function(srcs) .keep_pure("tpl_reach", srcs, function() .tpl_reach_core_now(srcs))
.tpl_reach_core_now <- function(srcs) {
  # (the names of the spots outside quotes)
  names_in <- function(x) {
    out <- character()
    for (t in x) {
      m <- gregexpr("(?<=\\{)[A-Za-z.][A-Za-z0-9._]*(?=\\})", t, perl = TRUE)[[1L]]
      if (m[1L] < 1L) next
      nm <- regmatches(t, list(m))[[1L]]
      at <- as.integer(m) - 1L
      ctx <- .r_text_ctx(t, at)
      out <- c(out, nm[ctx == "code"])
    }
    unique(out)
  }
  r_keys <- .tr_r_keys
  leaves <- function(x, tagged = FALSE, top = "") {
    if (inherits(x, "tfl_r") && is.character(x)) return(list(list(t = as.character(unclass(x)), tagged = TRUE)))
    if (is.character(x)) return(lapply(x, function(z) list(t = z, tagged = tagged)))
    if (is.list(x)) {
      nms <- names(x)
      out <- list()
      for (i in seq_along(x)) {
        k <- if (!is.null(nms) && nzchar(nms[i])) nms[i] else ""
        isr <- tagged || k %in% r_keys || (k == "derive" && top %in% c("data", "analysis"))
        out <- c(out, leaves(x[[i]], isr, if (nzchar(top)) top else k))
      }
      return(out)
    }
    list()
  }
  reach <- character()
  edges <- list()
  # (a derived value is made of what its operation puts together, not of what
  # it asks: `if`, `is`, `has`)
  made_of <- function(d, known) {
    if (!is.list(d)) return(d)
    # (`each`: its list's elements are put in `to` one by one: the list reaches R when
    # an element's name -- one that is no param -- stands in `to` outside quotes)
    if (!is.null(d$each) && !is.null(d$to)) {
      to_txt <- unlist(lapply(leaves(d$to), function(l) l$t))
      outside <- names_in(to_txt)
      if (!length(setdiff(outside, known))) d$each <- NULL
    }
    d[setdiff(names(d), c("if", "is", "has", "sep", "else_if"))]
  }
  all_known <- unique(unlist(lapply(srcs, function(z) if (is.list(z)) c(names(z$params), names(z$derive)))))
  for (src in srcs) {
    if (!is.list(src)) next
    for (lf in leaves(src[setdiff(names(src), c("params", "label", "derive"))])) {
      if (isTRUE(lf$tagged)) reach <- c(reach, names_in(lf$t))
    }
    for (dn in names(src$derive)) {
      # (what the derived name is made of, all its text: it is R when the name reaches R)
      txt <- unlist(lapply(leaves(made_of(src$derive[[dn]], all_known)), function(l) l$t))
      edges[[length(edges) + 1L]] <- list(to = dn, from = names_in(txt))
    }
  }
  # (a cell of an item's `conditions` is what a param of the item is: R when that param stands in R)
  cond_edges <- function(x) {
    if (!is.list(x)) return(NULL)
    out <- list()
    nms <- names(x)
    for (i in seq_along(x)) {
      k <- if (!is.null(nms) && nzchar(nms[i])) nms[i] else ""
      if (identical(k, "conditions") && is.list(x[[i]])) {
        # (a list of rows given whole, "{conditions}": its cells reach R when a param of the item does)
        ip <- if (!is.null(x$params)) as.character(unlist(x$params)) else NULL
        for (row in x[[i]]) if (is.character(row) && length(row) == 1L) {
          out[[length(out) + 1L]] <- list(to = ip, always = is.null(ip), from = unique(unlist(regmatches(
            row, gregexpr("(?<=\\{)[A-Za-z.][A-Za-z0-9._]*(?=\\})", row, perl = TRUE)))))
        }
        for (row in x[[i]]) if (is.list(row)) for (col in names(row)) {
          if (!nzchar(col) || col %in% c("analysis_id", "data")) next
          txt <- unlist(lapply(leaves(row[[col]]), function(l) l$t))
          out[[length(out) + 1L]] <- list(to = col, from = unique(unlist(regmatches(txt, gregexpr("(?<=\\{)[A-Za-z.][A-Za-z0-9._]*(?=\\})", txt, perl = TRUE)))))
        }
      } else out <- c(out, cond_edges(x[[i]]))
    }
    out
  }
  for (src in srcs) if (is.list(src)) edges <- c(edges, cond_edges(src[setdiff(names(src), c("params", "label"))]))
  repeat {
    before <- length(reach)
    for (e in edges) if (isTRUE(e$always) || any(e$to %in% reach)) reach <- unique(c(reach, e$from))
    if (length(reach) == before) break
  }
  unique(reach)
}
