# A data row's `levels:` and `join:` (spec 1-10-13, 1-10-16).
#
# The file writes them as maps; the report (and the analysis_data sheet, a
# column each) holds them as one text, as it holds `derive:`:
#
#   levels: {SEX: [M, F], AGEGR1: {order_by: AGEGR1N}}
#     SEX = c("M", "F") | AGEGR1 = order_by(AGEGR1N)
#   join: {data: adlb_sub, vars: {BASE: AVAL}, by: [USUBJID, PARAMCD]}
#     join(adlb_sub, BASE = AVAL, by = c(USUBJID, PARAMCD))
#
# `levels:` makes the column a factor of the values in that order, after
# `derive:` and before `then:`; no code list is put on that variable in the
# report (SR1200).  `join:` adds columns of another data row by their key (the
# subject's when `by:` is not written), after `where:` and `add:`, before
# `derive:`; a key twice in the joined data, and a name the row has, stop the
# program (SR1196, SR1197).
#
# `where:` is one condition, or a list of them (spec 1-10-17, tflspec#1383 C):
#
#   where: [!r 'PARAMCD == "{param}"', !r "{where}"]
#     PARAMCD == "OS" & AVAL > 0
#
# the items left once the template is filled (an empty or blank one goes)
# joined by " & ", an item whose own top is `|` or `||` in parentheses
# (.tpl_and()); one item is that condition, none no condition.  The report
# holds the joined text, its items on it (attribute "tfl_where_items"), so
# the file is written back as the list; a sheet's cell holds the list as
# YAML, `['PARAMCD == "OS"', 'AVAL > 0']`, which no condition of R starts
# with, and is read back as the list (.where_cell(), .where_cell_items()).

# Every form a `where` list is written in, as one list of its items: a list
# (tagged `!r` items, plain texts, both), a plain vector of texts (the YAML
# reader folds `['A == 1', 'B == 2']` into one), a `!r` vector, one text, a
# nested list.  A condition is one item (R's `|` inside it is its own); a list
# is ALL its items, "and" (spec 1-10-11, SR0862).  Anything else (one text, a
# map, `!unset`, NULL) as it is.  Every place that reads a `where` goes through
# here, so no form is read as "or" or dropped (R/spec_sheets.R pastes a
# vector with " | ", the separator of the lists that mean "each").
.where_norm <- function(w, place = NULL) {
  if (is.null(w) || inherits(w, "tfl_unset")) return(w)
  if (!is.null(attr(w, "tfl_where_items"))) return(w)
  # (a map of variable and value: its conditions, one a variable, R/where_map.R)
  is_map <- function(v) is.list(v) && !is.null(names(v)) && length(v) > 0L && !inherits(v, c("tfl_r", "tfl_unset", "tfl_empty", "tfl_call"))
  if (is_map(w)) return(lapply(unname(.where_map_r(w, place)), tfl_r))
  # (`where: {}`: an empty map is no condition and says so, it does not go by itself)
  if (is.list(w) && !is.object(w) && !length(w) && identical(names(w), character(0))) .where_map_r(w, place)
  one <- function(v) {
    if (is_map(v)) return(lapply(unname(.where_map_r(v, place)), tfl_r))
    if (is.list(v) && is.null(names(v)) && !inherits(v, c("tfl_r", "tfl_unset"))) return(unlist(lapply(v, one), recursive = FALSE))
    if (is.character(v) && length(v) > 1L) {
      return(lapply(seq_along(v), function(i) if (inherits(v, "tfl_r")) tfl_r(unclass(v)[[i]]) else unclass(v)[[i]]))
    }
    list(v)
  }
  if (is.list(w) || (is.character(w) && length(w) > 1L)) return(one(w))
  w
}

# A row's `where` as the report holds it: a list joined (NULL when no item
# is left), anything else as it is
.where_join <- function(w, place = NULL) {
  w0 <- w
  w <- .where_norm(w, place)
  if (!is.list(w) || inherits(w, c("tfl_r", "tfl_unset")) || !is.null(names(w))) return(w)
  keep <- Filter(function(v) {
    !is.null(v) && !inherits(v, "tfl_unset") && length(v) == 1L && !is.na(v) &&
      nzchar(trimws(as.character(unclass(v))))
  }, w)
  raw <- vapply(keep, function(v) trimws(as.character(unclass(v))), "")
  # (a condition the template's and the report's rows add up to has a sentinel
  # `# condition of ...` before each owner's: .where_both(); an empty one is none)
  sent <- grepl("^# condition of ", raw)
  owner <- rep(NA_character_, length(raw))
  cur <- NA_character_
  for (i in seq_along(raw)) {
    if (sent[i]) cur <- sub("^# condition of ", "", raw[i]) else owner[i] <- cur
  }
  full <- !sent
  keep <- keep[full]
  items <- raw[full]
  owner <- owner[full]
  # (the same condition in the template's and the report's stands once; known only once filled)
  dup <- vapply(seq_along(items), function(i) i > 1L && any(vapply(items[seq_len(i - 1L)], .r_same, NA, items[i])), NA)
  keep <- keep[!dup]; items <- items[!dup]; owner <- owner[!dup]
  if (!length(keep)) return(NULL)
  # (a report's own row before its template fills it: joined once filled)
  if (any(grepl(.tr_ref_re, items))) return(w)
  txt <- do.call(.tpl_and, as.list(items))
  if (length(items) > 1L && any(!is.na(owner))) txt <- .tpl_and_owned(items, owner)
  out <- if (any(vapply(keep, inherits, NA, "tfl_r"))) tfl_r(txt) else txt
  # (a map of several variables is ONE condition, not a list of them: no items to pick from)
  one_map <- is.list(w0) && !is.null(names(w0)) && !inherits(w0, c("tfl_r", "tfl_unset"))
  if (length(items) > 1L && !one_map) attr(out, "tfl_where_items") <- unname(items)
  # (whose each condition is, for a screen: the template's and the report's apart)
  if (length(items) > 1L && any(!is.na(owner))) attr(out, "tfl_where_owners") <- unname(owner)
  # (a condition the file wrote with a map: the map stays beside its R, and is
  # written again while the R is the one it says -- a changed condition is a new
  # value, which has none; SR1535)
  if (.where_has_map(w0)) attr(out, "tfl_where_form") <- list(form = w0, r = as.character(unclass(out))[1L])
  out
}

# (the app's: a condition as the file writes it, as the report holds it)
.where_in <- function(w, place = NULL) .where_join(w, place)

# Does a `where` as the file wrote it hold a map (alone or in a list)?
.where_has_map <- function(w) {
  is_map <- function(v) is.list(v) && !is.null(names(v)) && length(v) > 0L &&
    !inherits(v, c("tfl_r", "tfl_unset", "tfl_empty", "tfl_call"))
  is_map(w) || (is.list(w) && is.null(names(w)) && !inherits(w, c("tfl_r", "tfl_unset")) && any(vapply(w, .where_has_map, NA)))
}

# the conditions joined as .tpl_and() does, each after a comment of whose it is
.tpl_and_owned <- function(items, owner) {
  x <- vapply(vapply(items, .r_no_comments, ""), function(v) {
    if (.r_needs_brackets(v)) sprintf("(%s)", v) else v
  }, "")
  owner[is.na(owner)] <- "the template"
  paste0(sprintf("# condition of %s\n%s", owner, x), collapse = " &\n")
}

# R code without its `#` comments (one inside a string stays), the lines kept;
# code that does not parse is returned as it is
.r_no_comments <- function(code) {
  if (!grepl("#", code, fixed = TRUE)) return(code)
  pd <- tryCatch(utils::getParseData(parse(text = code, keep.source = TRUE)), error = function(e) NULL)
  pd <- pd[pd$token == "COMMENT", , drop = FALSE]
  if (is.null(pd) || !nrow(pd)) return(code)
  lines <- strsplit(code, "\n", fixed = TRUE)[[1L]]
  for (i in seq_len(nrow(pd))) lines[pd$line1[i]] <- substr(lines[pd$line1[i]], 1L, pd$col1[i] - 1L)
  paste(trimws(lines, "right"), collapse = "\n")
}

# Does a condition need brackets before it is joined with `&`?  By R's own
# parse: yes when its top call binds less tightly than `&` (`|`, `||`, `~`,
# `if`, `for`, `while`, `repeat`, `function`, an assignment, `?`), so what comes
# after it would fall into it.  A comparison, `%in%`, `!`, a call, a name, a
# bracket and `&` itself need none.  Text that does not parse is left as it is.
.r_needs_brackets <- function(v) {
  e <- tryCatch(str2lang(v), error = function(err) NULL)
  is.call(e) && is.symbol(e[[1L]]) &&
    as.character(e[[1L]]) %in% c("|", "||", "~", "if", "for", "while", "repeat", "function",
                                 "<-", "<<-", "=", "->", "->>", ":=", "?")
}

# Conditions together (`&`), each in brackets when it needs them; NULL
# when none
.tpl_and <- function(...) {
  x <- vapply(Filter(function(v) length(v) && !is.na(v[1L]) && nzchar(v[1L]), list(...)),
              function(v) as.character(v)[1L], "")
  # (an item's `# comment` would run on over the `&` and the items after it,
  # or over the `)` the program writes after a single condition)
  x <- vapply(x, .r_no_comments, "")
  if (length(x) < 2L) return(if (length(x)) unname(x))
  x <- vapply(x, function(v) if (.r_needs_brackets(v)) sprintf("(%s)", v) else v, "")
  paste(x, collapse = " & ")
}

# A `where` as ONE condition text for a sheet cell that holds no list of
# items (data.yml's populations, records and group levels; an analysis row's):
# every form of a list joined with " & ", an "or" item in brackets
.where_flat <- function(w, place = NULL) {
  j <- .where_join(w, place)
  if (is.null(j)) return(NA_character_)
  if (is.list(j)) return(.sheet_cell(j))
  if (inherits(j, "tfl_unset")) return(.sheet_cell(j))
  as.character(unclass(j))[1L]
}

# ... and as the file writes it: a joined list as its items (each `!r`)
.where_split <- function(w) {
  f <- attr(w, "tfl_where_form")
  if (!is.null(f) && is.character(w) && length(w) == 1L && !is.na(w) && .r_same(w, f$r)) return(f$form)
  items <- attr(w, "tfl_where_items")
  if (is.null(items)) items <- .where_cell_items(w)
  if (is.null(items)) return(w)
  lapply(items, tfl_r)
}

# A joined list's sheet cell: its items as a YAML list; anything else as it is
.where_cell <- function(w) {
  items <- attr(w, "tfl_where_items")
  if (is.null(items)) return(w)
  # (whose each part is: a `# condition of ...` item before the owner's first one)
  own <- attr(w, "tfl_where_owners")
  if (length(own) == length(items) && any(!is.na(own))) {
    out <- character()
    prev <- "\001"
    for (i in seq_along(items)) {
      if (!is.na(own[i]) && !identical(own[i], prev)) out <- c(out, paste0("# condition of ", own[i]))
      prev <- own[i]
      out <- c(out, items[i])
    }
    items <- out
  }
  sq <- function(s) paste0("'", gsub("'", "''", s, fixed = TRUE), "'")
  paste0("[", paste(vapply(items, sq, ""), collapse = ", "), "]")
}

# A sheet cell's items when it is a YAML list (`[...]`), else NULL
.where_cell_items <- function(x) {
  if (!is.character(x) || length(x) != 1L || is.na(x) || !grepl("^\\s*\\[.*\\]\\s*$", x)) return(NULL)
  v <- tryCatch(yaml::yaml.load(x), error = function(e) NULL)
  if (!is.list(v) && !is.character(v)) return(NULL)
  v <- as.character(unlist(v))
  v <- trimws(v[!is.na(v)])
  v[nzchar(v)]
}

# A sheet's `where` cells, a YAML list joined (the condition the program
# writes)
.where_cells_joined <- function(x) {
  vapply(x, function(v) {
    items <- .where_cell_items(v)
    if (is.null(items)) v else if (!length(items)) NA_character_ else {
      j <- .where_join(lapply(items, tfl_r))
      if (is.null(j)) NA_character_ else if (is.list(j)) do.call(.tpl_and, as.list(items[!grepl("^# condition of ", items)])) else as.character(unclass(j))
    }
  }, "", USE.NAMES = FALSE)
}

# A data row as the file says it, as the report holds it
.data_row_in <- function(e) {
  e <- .derive_map_in(e)
  if (!is.list(e) || inherits(e, "tfl_unset")) return(e)
  who <- paste0("data row ", as.character(unlist(e[["id"]]) %||% "?")[1L])
  if ("where" %in% names(e)) e["where"] <- list(.where_join(e[["where"]], paste0(who, ", `where`")))
  if ("where" %in% names(e) && is.null(e[["where"]])) e[["where"]] <- NULL
  lv <- e[["levels"]]
  if (is.list(lv) && !inherits(lv, "tfl_unset")) {
    if (is.null(names(lv)) || !all(nzchar(names(lv)))) {
      stop(who, ": `levels:` is a map, a variable and its values: `levels: {SEX: [M, F]}`.", call. = FALSE)
    }
    e[["levels"]] <- .levels_cell(lv)
  }
  jn <- e[["join"]]
  if (is.list(jn) && !inherits(jn, "tfl_unset")) e[["join"]] <- .join_cell(jn, who)
  e
}

# ... and as the file says it again
.data_row_out <- function(e) {
  if (!is.list(e) || inherits(e, "tfl_unset")) return(e)
  # (not an `!unset`, which is a text of its own kind)
  one_text <- function(v) is.character(v) && !is.object(v) && length(v) == 1L && is.null(names(v)) && !is.na(v)
  if (one_text(e[["levels"]])) e[["levels"]] <- .levels_map(e[["levels"]])
  if (one_text(e[["join"]])) e[["join"]] <- .join_map(e[["join"]])
  if (!is.null(e[["where"]])) e[["where"]] <- .where_split(e[["where"]])
  e
}

.join_form <- "`join: {data: <data row>, vars: {<new>: <variable>} or [<variable>], by: [<key>]}`"

# The join map (or a list of them) as the one text
.join_cell <- function(j, who) {
  if (!is.null(names(j))) j <- list(j)
  one <- function(m) {
    bad <- function() stop(who, ": `join:` is ", .join_form, ", one or a list of them.", call. = FALSE)
    if (!is.list(m) || is.null(names(m)) || !all(names(m) %in% c("data", "vars", "by"))) bad()
    d <- as.character(unlist(m[["data"]]))
    v <- unlist(m[["vars"]])
    if (length(d) != 1L || !length(v) || !is.character(v)) bad()
    by <- as.character(unlist(m[["by"]]))
    new <- names(v) %||% rep("", length(v))
    by <- if (length(by) > 1L) sprintf("by = c(%s)", paste(by, collapse = ", ")) else if (length(by)) paste("by =", by)
    sprintf("join(%s)", paste(c(d, ifelse(nzchar(new) & new != v, paste(new, "=", v), v), by), collapse = ", "))
  }
  paste(vapply(j, one, ""), collapse = " | ")
}

# The joins of a cell: each `data`, `vars` (its variables, named by what they
# are called in the row) and `by`; NULL for a piece that is no join()
.join_parts <- function(x, subj = NULL) {
  lapply(.split_bar(x), function(p) {
    e <- tryCatch(str2lang(p), error = function(err) NULL)
    if (!is.call(e) || !identical(e[[1L]], quote(join)) || length(e) < 3L) return(NULL)
    a <- as.list(e)[-1L]
    nm <- names(a) %||% rep("", length(a))
    by <- if ("by" %in% nm) all.vars(a[[match("by", nm)]]) else subj
    v <- a[-1L][nm[-1L] != "by"]
    if (!is.name(a[[1L]]) || !length(v) || !all(vapply(v, is.name, NA))) return(NULL)
    vars <- vapply(v, as.character, "")
    new <- names(v) %||% rep("", length(v))
    list(data = as.character(a[[1L]]), vars = stats::setNames(unname(vars), ifelse(nzchar(new), new, vars)), by = by)
  })
}

.join_map <- function(x) {
  p <- .join_parts(x)
  if (!length(p) || any(vapply(p, is.null, NA))) return(x)
  out <- lapply(p, function(j) {
    same <- all(names(j$vars) == j$vars)
    c(list(data = j$data, vars = if (same) as.list(unname(j$vars)) else as.list(j$vars)),
      if (length(j$by)) list(by = as.list(j$by)))
  })
  if (length(out) == 1L) out[[1L]] else out
}

# A row's `join` (the text, or the file's map) with its data renamed by `swap`
.join_renamed <- function(x, swap) {
  if (is.character(x) && length(x) == 1L && is.null(names(x)) && !is.na(x)) {
    p <- .split_bar(x)
    d <- vapply(.join_parts(x), function(j) j$data %||% NA_character_, "")
    for (k in which(!is.na(d))) p[k] <- sub(d[k], swap(d[k]), p[k], fixed = TRUE)
    return(paste(p, collapse = " | "))
  }
  if (!is.list(x) || inherits(x, "tfl_unset")) return(x)
  one <- function(m) {
    if (is.list(m) && !is.null(m[["data"]])) m[["data"]] <- swap(m[["data"]])
    m
  }
  if (is.null(names(x))) lapply(x, one) else one(x)
}

# The columns the joins of some rows add
.join_names <- function(cells) {
  as.character(unlist(lapply(cells, function(x) lapply(.join_parts(x), function(j) names(j$vars)))))
}

# The data rows the rows `ids` join
.adata_joined <- function(ad, ids) {
  cells <- ad[["join"]][match(ids, ad$data_id)]
  as.character(unlist(lapply(cells, function(x) lapply(.join_parts(x), function(j) j$data))))
}

# The variables a report's data rows give their levels: no code list is put
# on them in that report (SR1200)
.levels_vars <- function(cells) {
  unique(trimws(sub("=.*$", "", unlist(lapply(cells, .split_bar)))))
}

# The columns a row's `levels` read: its variables, and those of order_by()
.levels_reads <- function(cell) {
  p <- .split_bar(cell)
  rhs <- trimws(sub("^[^=]*=", "", p))
  by <- sub("^order_by[(](.*)[)]$", "\\1", rhs)
  c(trimws(sub("=.*$", "", p)), by[by != rhs])
}

# A row's `levels` as the steps of its pipe: the values as the code lists
# are put (set_levels(): a value not among them stops, SR1201), an order by
# another variable as a factor()
.row_levels_steps <- function(cell) {
  p <- .split_bar(cell)
  if (!length(p)) return(character())
  v <- trimws(sub("=.*$", "", p))
  rhs <- trimws(sub("^[^=]*=", "", p))
  by <- sub("^order_by[(](.*)[)]$", "\\1", rhs)
  is_by <- by != rhs
  c(if (any(!is_by)) sprintf("set_levels(%s)", paste(v[!is_by], "=", rhs[!is_by], collapse = ", ")),
    if (any(is_by)) sprintf("dplyr::mutate(%s)", paste(sprintf(
      "%s = factor(%s, levels = unique(%s[order(%s)]))", v[is_by], v[is_by], v[is_by], by[is_by]), collapse = ", ")))
}

# The joins of the row `id`, made from `base`: the checks before it (one
# statement) and the steps of its pipe
.join_steps <- function(id, base, joins) {
  if (!length(joins)) return(NULL)
  checks <- unlist(lapply(joins, function(j) {
    nm <- c(sprintf("%s: join: %s has more than one row of a %s", id, j$data, paste(j$by, collapse = ", ")),
            sprintf("%s: join: %s is already in it", id, names(j$vars)))
    stats::setNames(c(sprintf("!anyDuplicated(%s[%s])", j$data, .lay(.c_str(j$by), width = Inf)),
                      sprintf("!%s %%in%% names(%s)", q(names(j$vars)), base)), nm)
  }))
  steps <- vapply(joins, function(j) {
    cols <- ifelse(names(j$vars) == j$vars, j$vars, paste(names(j$vars), "=", j$vars))
    sprintf("dplyr::left_join(dplyr::select(%s, %s), by = %s, relationship = \"many-to-one\")",
            j$data, paste(c(j$by, cols), collapse = ", "), .lay(.c_str(j$by), width = Inf))
  }, "")
  list(checks = .lay(.cl("stopifnot", as.list(checks))), steps = steps)
}
