# A report's code list that refers to one of the study's lists (A7): `SEX:
# {list: SEX}`, all the codes of the study's list SEX in its order, or `SEX:
# {list: SEX, codes: [F, M]}`, those of its codes in the order written.  The
# labels are the study's.  The reference stays as written in the report's
# file and on the sheets (the codelists sheet's `list` cell); where the
# study is known it is made into the rows a list written in place has
# (`{value, label}`), so a program is written the same either way.

# Is a report's code list a reference to the study's (a map with `list:`)?
.cl_is_ref <- function(l) {
  is.list(l) && !is.null(names(l)) && "list" %in% names(l)
}

# A reference as read: list(list = <name>) or list(list = <name>, codes =
# list(<code>, ...)).  `v`, `id`: the variable and the report, for the error.
.cl_ref_norm <- function(l, v, id = NULL) {
  bad <- function(what) {
    stop(if (!is.null(id)) paste0(id, ": "), "codelists: ", v, ": ", what,
         " A reference to the study's list is {list: <name>} or {list: <name>, codes: [<code>, ...]}.",
         call. = FALSE)
  }
  more <- setdiff(names(l), c("list", "codes"))
  if (length(more)) bad(paste0("`", more[1L], "` is not a key of a reference."))
  nm <- l$list
  if (!is.character(nm) || length(nm) != 1L || is.na(nm) || !nzchar(trimws(nm))) {
    bad("`list` is the name of one of the study's lists.")
  }
  out <- list(list = trimws(nm))
  if (!is.null(l$codes)) {
    one <- vapply(as.list(l$codes), function(k) is.atomic(k) && length(k) == 1L && !is.na(k), NA)
    if (!length(one) || !all(one)) bad("`codes` is a list of the list's codes.")
    out$codes <- as.list(as.character(unlist(l$codes, use.names = FALSE)))
    dup <- .cl_codes_dup(out$codes)
    if (!is.null(dup)) bad(paste0("`codes` has \"", dup, "\" twice (a code is a level once)."))
  }
  out
}

# the first code a pick has twice, else NULL
.cl_codes_dup <- function(codes) {
  codes <- unlist(codes, use.names = FALSE)
  k <- anyDuplicated(codes)
  if (k) codes[[k]]
}

# A reference's rows: its codes, each {value, label} with the study's label
# (a list of codes alone: the code), as a list written in place has them.
# `study_cl`: the study's lists (study$codelists); `what`: who says it.
.cl_ref_rows <- function(ref, v, study_cl, id, what) {
  where <- sprintf("%s: report %s, the code list of %s", what, id %||% "(no id)", v)
  x <- study_cl[[ref$list]]
  if (!length(x)) {
    stop(where, " refers to ", .cl_ref_no_list(ref$list, study_cl), ".", call. = FALSE)
  }
  codes <- .study_list_codes(x)
  lab <- stats::setNames(as.character(unname(x)), codes)
  want <- if (is.null(ref$codes)) codes else unlist(ref$codes, use.names = FALSE)
  miss <- setdiff(want, codes)
  if (length(miss)) {
    stop(where, " picks ", .cl_ref_no_codes(ref$list, miss, codes), ".", call. = FALSE)
  }
  lapply(want, function(k) list(value = k, label = lab[[k]]))
}

# The same for the sheets: a list or a code the study has not got gives one
# row of no code, so the `list` cell is kept and the study still opens (the
# check, and the programs, say it)
.cl_ref_rows_or_cell <- function(ref, v, study_cl, id) {
  tryCatch(.cl_ref_rows(ref, v, study_cl, id, "sheets"), error = function(e) list(list()))
}

# A study's list's codes, in its order (study$codelists$X: the codes, named
# by the code when labelled)
.study_list_codes <- function(x) as.character(names(x) %||% unname(x))

# The words for a list the study has not got and for codes its list has
# not got: one text for the reader that stops and for tfl_check_spec()'s
# row (R/check_spec_study_refs.R).  `lists`: the study's lists; one it has
# with no code is empty, not missing.
.cl_ref_no_list <- function(name, lists) {
  have <- names(lists)
  if (name %in% have) {
    return(paste0("the study's list ", name, ", which is empty (spec/defaults.yml `codelists:` ", name,
                  " has no codes)"))
  }
  paste0("the study's list ", name, ", which the study has not got (spec/defaults.yml `codelists:` and ",
         "its series' have ",
         if (length(have)) paste(have, collapse = ", ") else "none", ")")
}
.cl_ref_no_codes <- function(name, miss, codes) {
  paste0(paste0("\"", miss, "\"", collapse = ", "), " from the study's list ", name,
         ", which has not got ", if (length(miss) > 1L) "them" else "it",
         " (its codes: ", paste(codes, collapse = ", "), ")")
}

# A report's code lists with each reference made into its rows
.codelists_refs <- function(cl, study_cl, id, what) {
  for (v in names(cl)) {
    if (.cl_is_ref(cl[[v]])) cl[[v]] <- .cl_ref_rows(cl[[v]], v, study_cl, id, what)
  }
  cl
}

# A reference as the sheets' `list` cell -- `SEX` (all its codes), `SEX: F |
# M` (those codes) -- and back.  A list name with `:` or a code with `|`
# would be read back as something else: it stops (`where`: who says it).
.cl_ref_cell <- function(ref, where = NULL) {
  codes <- unlist(ref$codes)
  cell <- if (is.null(codes)) ref$list else paste0(ref$list, ": ", paste(codes, collapse = " | "))
  bad <- function(why, how) {
    stop(if (!is.null(where)) paste0(where, ": "), "the reference to the study's list ", ref$list,
         " cannot be the codelists sheet's `list` cell \"", cell, "\": ", why, " ", how, call. = FALSE)
  }
  if (grepl(":", ref$list, fixed = TRUE)) {
    bad("a list name with \":\" is read back as the name before it.",
        "Rename the study's list (a name such as SEX), or write the report's list in place.")
  }
  pipe <- codes[grepl("|", codes, fixed = TRUE)]
  if (length(pipe)) {
    bad(paste0("a code with \"|\" (\"", pipe[1L], "\") is read back as two codes."),
        "Write the report's list in place ({value, label} rows), or take the list whole ({list: <name>}).")
  }
  cell
}
# (`where`: the report and the variable, for the error: a cell with no list
# name, or a code picked twice, would be written as a file the reader refuses)
.cl_ref_from_cell <- function(cell, where = NULL) {
  out <- list(list = trimws(sub(":.*$", "", cell)))
  codes <- if (grepl(":", cell, fixed = TRUE)) .conv_split(sub("^[^:]*:", "", cell))
  if (length(codes)) out$codes <- as.list(codes)
  bad <- function(why) {
    stop(if (!is.null(where)) paste0(where, ": "), "the codelists sheet's `list` cell \"", cell, "\" ", why,
         " It is the study's list (`SEX`), or the list and the codes picked (`SEX: F | M`).", call. = FALSE)
  }
  if (!nzchar(out$list)) bad("names no list.")
  dup <- .cl_codes_dup(out$codes)
  if (!is.null(dup)) bad(paste0("picks \"", dup, "\" twice (a code is a level once)."))
  out
}

# The `list` cell a report's rows of one variable give, else NULL (all
# blank).  The rows agree: every cell the same, or every cell blank; else it
# stops, naming the cells.
.cl_list_cell <- function(rows) {
  lc <- rows$list
  if (is.null(lc) || !length(lc)) return(NULL)
  lc <- trimws(as.character(lc))
  blank <- is.na(lc) | !nzchar(lc)
  if (all(blank)) return(NULL)
  cells <- unique(ifelse(blank, "(blank)", lc))
  if (length(cells) > 1L) {
    id <- if (is.null(rows$output_id)) NA_character_ else rows$output_id[1L]
    stop("The codelists sheet: report ", id, ", variable ", rows$variable[1L],
         ": its rows' `list` cells differ (", paste0("\"", cells, "\"", collapse = ", "), "). ",
         "Give every row of the variable the same `list` cell (the study's list it is), ",
         "or leave them all blank (the rows are the list).", call. = FALSE)
  }
  cells
}

# Are a reference's rows on a sheet (`value`, `label`, `order`) other than
# the study's rows they were written from (`want`, .cl_ref_rows())?
.cl_ref_rows_edited <- function(rows, want) {
  val <- as.character(rows$value)
  lab <- if (is.null(rows$label)) rep(NA_character_, length(val)) else as.character(rows$label)
  if (!is.null(rows$order)) {
    o <- suppressWarnings(as.numeric(rows$order))
    k <- order(is.na(o), o, seq_along(val))
    val <- val[k]
    lab <- lab[k]
  }
  lab <- ifelse(is.na(lab) | !nzchar(trimws(lab)), val, lab)
  # (a reference has no parent codes: an `under` cell is an edit too)
  un <- rows[["under"]]
  !identical(val, vapply(want, function(r) r$value, "")) ||
    !identical(lab, vapply(want, function(r) r$label, "")) ||
    (!is.null(un) && any(!is.na(un) & nzchar(trimws(as.character(un)))))
}

# The one source of a reference's codes where rows reach a program: the
# rows of each report's variable that have a `list` cell are made again from
# the study's list (.cl_ref_rows()), never taken as the sheet has them.
# `rows`: code list rows (`output_id`, `variable`, `value`, `label`, ...,
# `list`); `study_cl`: the study's lists (study$codelists), NULL when they
# are not known.  A list or code the study has not got: `unknown = "stop"`
# (a program is written: the error names the report, the variable and the
# list), `"drop"` (the variable's rows left out: the sheets are read, not a
# program written).  With no study lists, the rows are as written, unless
# they have no code (a reference the study has not got): that stops (or is
# left out) the same way.
.cl_rows_from_study <- function(rows, study_cl, what, unknown = c("stop", "drop")) {
  unknown <- match.arg(unknown)
  if (!is.data.frame(rows) || !nrow(rows) || is.null(rows[["list"]])) return(rows)
  lc <- trimws(as.character(rows[["list"]]))
  if (!any(!is.na(lc) & nzchar(lc))) return(rows)
  oid <- if (is.null(rows[["output_id"]])) rep(NA_character_, nrow(rows)) else as.character(rows[["output_id"]])
  key <- paste(oid, rows[["variable"]], sep = " / ")
  out <- lapply(unique(key), function(k) {
    g <- rows[key == k, , drop = FALSE]
    cell <- .cl_list_cell(g)
    if (is.null(cell)) return(g)
    id <- oid[key == k][1L]
    v <- g[["variable"]][1L]
    where <- sprintf("%s: report %s, the code list of %s", what, id, v)
    if (is.null(study_cl)) {
      if (!anyNA(g[["value"]])) return(g)
      if (unknown == "drop") return(g[0L, , drop = FALSE])
      stop(where, " refers to the study's list in its `list` cell \"", cell, "\", and the sheets have no code ",
           "of it: the study has not got that list or code (spec/defaults.yml `codelists:`).", call. = FALSE)
    }
    ref <- .cl_ref_from_cell(cell, sprintf("report %s, variable %s", id, v))
    rr <- if (unknown == "stop") .cl_ref_rows(ref, v, study_cl, id, what) else
      tryCatch(.cl_ref_rows(ref, v, study_cl, id, what), error = function(e) NULL)
    if (is.null(rr)) return(g[0L, , drop = FALSE])
    new <- g[rep(1L, length(rr)), , drop = FALSE]
    new[["value"]] <- vapply(rr, function(r) r$value, "")
    if (!is.null(new[["label"]])) new[["label"]] <- vapply(rr, function(r) r$label, "")
    if (!is.null(new[["order"]])) {
      new[["order"]] <- if (is.numeric(g[["order"]])) seq_along(rr) else as.character(seq_along(rr))
    }
    if (!is.null(new[["under"]])) new[["under"]] <- rep(g[["under"]][NA_integer_], length(rr))
    new
  })
  res <- do.call(rbind, out)
  rownames(res) <- NULL
  res
}

# ---- the study's lists on the sheets ------------------------------------------

# The study_codelists sheet: the study's lists (defaults.yml `codelists:`),
# a code a row -- the list's name, the code, its label (blank: the list has
# none), its place
.study_codelists_columns <- c("name", "value", "label", "order")

# The sheet back as defaults.yml's `codelists:`, each list in its order
# (`order`, else the rows'): `{value, label}` rows, or the codes alone when
# no row has a label
.conv_study_codelists <- function(d) {
  if (is.null(d) || !nrow(d)) return(list())
  d <- d[!is.na(d$name) & nzchar(trimws(d$name)) & !is.na(d$value), , drop = FALSE]
  out <- list()
  for (nm in unique(d$name)) {
    r <- d[d$name == nm, , drop = FALSE]
    o <- if (is.null(r$order)) rep(NA_real_, nrow(r)) else suppressWarnings(as.numeric(r$order))
    r <- r[order(is.na(o), o, seq_len(nrow(r))), , drop = FALSE]
    lab <- if (is.null(r$label)) rep(NA_character_, nrow(r)) else as.character(r$label)
    lab[!is.na(lab) & !nzchar(trimws(lab))] <- NA_character_
    shown <- lapply(seq_len(nrow(r)), function(i) .cl_display_cells(r, i))
    out[[trimws(nm)]] <- if (all(is.na(lab)) && !length(unlist(shown))) as.list(as.character(r$value)) else
      lapply(seq_len(nrow(r)), function(i) {
        m <- list(value = as.character(r$value[i]))
        if (!is.na(lab[i])) m$label <- lab[i]
        c(m, shown[[i]])
      })
  }
  out
}

# A list a report refers to must not vanish (SR0612).  `old`: the study's
# lists (names) it had, i.e. the `codelists:` of the defaults.yml being
# written over; `now`: the lists the study_codelists sheet gives (names);
# `cl`: the codelists sheet (rows with `output_id` and a `list` cell).  A
# list the study had, that a report refers to and that the sheet no longer
# has, stops -- whether or not the series has a list of the same name (then
# the reference would be quietly taken from the series).  Nothing is written
# before it: the one rule of tfl_yaml_from_sheets() and of
# tfl_convert_sheets_to_yaml(), which calls it.
.conv_codelists_gone_stop <- function(old, now, cl, fn = "tfl_yaml_from_sheets()") {
  if (is.null(cl) || !is.data.frame(cl) || is.null(cl[["list"]]) || !length(old)) return(invisible())
  lc <- trimws(as.character(cl[["list"]]))
  ok <- !is.na(lc) & nzchar(lc)
  nm <- trimws(sub(":.*$", "", lc))
  oid <- if (is.null(cl$output_id)) rep(NA_character_, nrow(cl)) else as.character(cl$output_id)
  gone <- setdiff(unique(nm[ok & nm %in% old]), now)
  if (!length(gone)) return(invisible())
  what <- vapply(gone, function(g) {
    r <- unique(oid[ok & nm == g])
    r <- r[!is.na(r)]
    paste0(g, " (report", if (length(r) > 1L) "s", " ", paste(r, collapse = ", "), ")")
  }, "")
  stop(fn, ": the study's code list", if (length(gone) > 1L) "s", " ", paste(what, collapse = "; "),
       if (length(gone) > 1L) " are" else " is", " in spec/defaults.yml `codelists:` and the report",
       if (length(gone) > 1L) "s refer" else " refers", " to ",
       if (length(gone) > 1L) "them" else "it", ", but the study_codelists sheet has no ",
       if (length(gone) > 1L) "such lists" else "such list", ". Nothing was written. ",
       "Put the list back on the study_codelists sheet, or remove the reference from the codelists ",
       "sheet's `list` cell of the report.", call. = FALSE)
}

# ---- the study's own lists by a variable's name (SR1546 to SR1548) --------------

# The study's own lists (spec/defaults.yml `codelists:`, never a series')
# that a report takes by the name of a variable it reads, when it did not
# define the variable itself: not `own` (its `codelists:`, whole), not
# `levels_vars` (a data row's `levels:`, SR1200), not `define_vars` (a
# variable adam_levels puts a define list on: that list goes first).
# Returns the lists by name, in the study's order.
.cl_implicit <- function(study_cl, vars, own = character(), levels_vars = character(),
                         define_vars = character()) {
  vars <- setdiff(vars, c(own, levels_vars, define_vars))
  .lists_ask(vars)
  mine <- .study_own_codelists(.lists_plain(study_cl) %||% list())
  take <- intersect(names(mine), vars)
  mine[take[lengths(mine[take]) > 0L]]
}

# The variables a resolved report reads: those of its analyses (`an`); a
# listing, a figure or a table of records names its columns in its content
# and data rows too, every word of which is looked up (the step leaves a
# column a data does not have alone)
.report_read_vars <- function(out, an) {
  vars <- character()
  if (length(an)) {
    # (the sheet's cells: one text a row, `a | b` for several, NA for none)
    cell <- function(cn) vapply(an, function(i) {
      x <- as.character(unlist(i[[cn]]))
      if (length(x)) paste(x, collapse = " | ") else NA_character_
    }, "")
    vars <- .ard_read_vars(list(by = cell("by"), strata = cell("strata"), variables = cell("variables"),
                                ards = lapply(an, function(i) i[["ards"]]),
                                args = cell("args"), code = cell("code"), post = cell("post")))
  }
  if (length(an) && identical(out$kind %||% "table", "table")) return(vars)
  text <- function(x) {
    # (a plot card holds its items beside its arguments)
    if (inherits(x, "tfl_item")) x <- list(x$args, x$items)
    if (is.list(x)) return(unlist(lapply(x, text), use.names = FALSE))
    if (is.character(x)) as.character(x)
  }
  words <- unlist(regmatches(t <- text(list(out$content, lapply(.output_data_rows(out), unclass))),
                             gregexpr("[A-Za-z][A-Za-z0-9_.]*", t)))
  unique(c(vars, words))
}

# A report's code lists without those .fold_open_codelists() put there: what
# a writer of the report (its file, the sheets, the workbook) keeps
.written_codelists <- function(cl) {
  cl[!vapply(cl, function(l) isTRUE(attr(l, "open")), NA)]
}

# The variables of `lists` that the report's datasets (`from`, the names its
# data rows read) hold as numbers: a list of their name is not for them, its
# order nor its labels (SR1546).  Only a list whose codes are all numbers can
# be: no dataset is looked at for another
.numeric_of <- function(study, from, lists) {
  ask <- names(lists)[vapply(lists, function(l) {
    !anyNA(suppressWarnings(as.numeric(.study_list_codes(l))))
  }, NA)]
  if (!length(ask) || is.null(study$dir)) return(character())
  have <- study$data$datasets %||% list()
  ids <- toupper(vapply(have, function(z) as.character(z$dataset %||% NA_character_)[1L], ""))
  read <- unique(toupper(from))
  found <- character()
  for (k in which(ids %in% read)) {
    path <- as.character(have[[k]]$path %||% NA_character_)[1L]
    if (is.na(path) || !nzchar(path)) next
    if (!grepl("^([A-Za-z]:)?[/\\\\]", path)) path <- file.path(study$dir, path)
    if (!file.exists(path)) next
    found <- c(found, intersect(ask, .data_numeric_cols(path)))
  }
  unique(found)
}

# The study's own lists a report takes by a variable's name, as the resolved
# report's `codelists` hold a written list (rows of {value, label}), marked
# `open`: what the labels and the order of its table, listing or figure, and
# its ARD program, are made from (SR1546).  Of the report: `vars` it reads,
# `own` those it has a list of, `levels_vars` those a data row's `levels:`
# defines, `from` the datasets its data rows read, `items` its analyses and
# their `ards` calls, `cols` the columns of its column header.  `drop_empty`:
# the list of an item or a visit -- a variable the analyses only split by,
# that is no column of the table -- whose listed value with no record is no
# row; a group's column is N = 0 and a category's row 0 (SR1548)
.open_codelists <- function(study, vars, own, levels_vars, from, items, cols) {
  meta <- study$adam_meta
  define <- if (!identical(.study_adam_levels(study), "none") && length(meta$variables)) {
    as.character(meta$variables$variable[!is.na(meta$variables$codelist)])
  }
  open <- .cl_implicit(study$codelists, vars, own, levels_vars, define)
  open <- open[setdiff(names(open), .numeric_of(study, from, open))]
  if (!length(open)) return(list())
  # (an analysis's own calls, `ards:`, split too: a by-visit table's
  # parameter and visit stand there alone.  A call that counts them there, a
  # corner of the table, does not make them a category)
  named <- function(items, keys) unlist(lapply(items, function(i) {
    if (is.list(i)) .split_bar(paste(unlist(i[keys]), collapse = " | "))
  }))
  calls <- unlist(lapply(items, function(i) i[["ards"]]), recursive = FALSE)
  gone <- if (length(cols)) setdiff(named(c(items, calls), c("by", "strata")), c(cols, named(items, "variables")))
  stats::setNames(lapply(names(open), function(v) {
    codes <- .study_list_codes(open[[v]])
    lab <- if (is.null(names(open[[v]]))) rep(NA_character_, length(codes)) else as.character(unname(open[[v]]))
    # (with the values' colours, shapes and line types, for a figure's groups)
    shown <- attr(study$codelists, "display")[[v]]
    structure(lapply(seq_along(codes), function(k) c(list(value = codes[k], label = lab[k]), shown[[codes[k]]])),
              open = TRUE, drop_empty = v %in% gone)
  }), names(open))
}

# A resolved report's code lists with the study's it takes by name
.fold_open_codelists <- function(out, study) {
  cl <- out$codelists %||% list()
  if (!length(.lists_plain(study$codelists))) {
    # (the first list a study gets may be one of this report's)
    .lists_ask("*")
    return(cl)
  }
  an <- out$ard$analyses
  if (!is.list(an)) an <- list()
  rows <- .output_data_rows(out)
  open <- .open_codelists(study, vars = .report_read_vars(out, an), own = names(cl),
                          levels_vars = .levels_vars(lapply(rows, function(r) r[["levels"]])),
                          from = unlist(lapply(rows, function(r) r[["from"]])), items = an,
                          cols = if (!inherits(out$content, "tfl_r")) .header_n_cols(out$content))
  cl[names(open)] <- open
  cl
}
