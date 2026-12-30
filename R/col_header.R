# The column header of a table, written in one argument, `col_header` (SR1399 to
# SR1404): the cells a template makes for its own arguments (the automatic
# header), whether a given header is that one (unedited), and a given header
# fitted to other arguments.  All three read the template's own derive, once:
# the resolver keeps what the three need in the attribute "col_header" of the
# resolved report (.tr_col_header_info()).  No data is read.
#
# The cells of a header, as a data frame of eight text columns, NA where a cell
# does not set one: line, cols, span, text, align, bold, border_top,
# border_bottom (bold and the borders as "true" / "false").  Attribute "lines":
# a data frame (line, variable): the column variable each line stands for, NA
# for a line of none; the one answer of the check and of the screen.

.ch_names <- c("line", "cols", "span", "text", "align", "bold", "border_top", "border_bottom")

# cells (a list of maps, as a template or a report writes them, or a data frame)
# as the data frame of eight text columns
.ch_frame <- function(cells) {
  empty <- as.data.frame(matrix(character(), 0L, length(.ch_names), dimnames = list(NULL, .ch_names)),
                         stringsAsFactors = FALSE)
  if (is.null(cells) || !length(cells)) return(empty)
  rows <- if (is.data.frame(cells)) {
    lapply(seq_len(nrow(cells)), function(i) as.list(cells[i, , drop = FALSE]))
  } else {
    .ch_flat(cells)
  }
  one <- function(r) {
    vapply(.ch_names, function(k) {
      v <- r[[k]]
      if (is.null(v) || !length(v) || (length(v) == 1L && is.na(v))) return(NA_character_)
      if (is.logical(v)) tolower(as.character(v[1L])) else as.character(v[1L])
    }, "")
  }
  m <- do.call(rbind, lapply(rows, one))
  out <- as.data.frame(m, stringsAsFactors = FALSE)
  names(out) <- .ch_names
  rownames(out) <- NULL
  out
}

# a list of cells that holds lists of cells (a derive's pieces) as one list
.ch_flat <- function(x) {
  if (!is.list(x)) return(list())
  if (!is.null(names(x)) && any(c("line", "cols") %in% names(x))) return(list(x))
  unlist(lapply(x, .ch_flat), recursive = FALSE)
}

# the cells of a data frame as the maps a report writes (NA left out; bold and
# the borders as logicals)
.ch_cells <- function(frame) {
  lapply(seq_len(nrow(frame)), function(i) {
    r <- as.list(frame[i, , drop = FALSE])
    r <- r[!vapply(r, function(v) is.na(v), NA)]
    for (k in intersect(c("bold", "border_top", "border_bottom"), names(r))) r[[k]] <- identical(r[[k]], "true")
    r
  })
}

# The column keys a cell names: its span (a key's name), the key of `KEY = value`
# in its cols, and the tokens {col} (the last key) and {col1}, {col2} ... (the
# keys in order) in its text.
.ch_cell_keys <- function(span, cols, text, keys) {
  hit <- character()
  if (!is.na(span) && span %in% keys) hit <- c(hit, span)
  if (!is.na(cols)) {
    for (part in trimws(strsplit(cols, "|", fixed = TRUE)[[1L]])) {
      k <- trimws(sub("=.*$", "", part))
      if (grepl("=", part, fixed = TRUE) && k %in% keys) hit <- c(hit, k)
    }
  }
  if (!is.na(text) && length(keys)) {
    if (grepl("\\{col\\}", text)) hit <- c(hit, keys[length(keys)])
    for (i in seq_along(keys)) if (grepl(paste0("\\{col", i, "\\}"), text)) hit <- c(hit, keys[i])
  }
  unique(hit)
}

# a header's lines: a data frame (line, variable), a row for each column
# variable (a key) or column (a `must` one, the risk difference) a cell of the
# line names, in the keys' order; a line that names none has one row, NA.  The
# one answer of the check and of the screen.
.ch_lines <- function(frame, keys, must = character()) {
  lines <- unique(frame$line)
  lines <- lines[order(suppressWarnings(as.numeric(lines)))]
  out <- lapply(lines, function(l) {
    f <- frame[frame$line %in% l, , drop = FALSE]
    hit <- unique(unlist(lapply(seq_len(nrow(f)), function(i) .ch_cell_keys(f$span[i], f$cols[i], f$text[i], keys))))
    hit <- keys[keys %in% hit]
    m <- must[must %in% trimws(unlist(strsplit(f$cols[!is.na(f$cols)], "|", fixed = TRUE)))]
    v <- c(hit, m)
    data.frame(line = l, variable = if (length(v)) v else NA_character_, stringsAsFactors = FALSE)
  })
  if (!length(out)) return(data.frame(line = character(), variable = character(), stringsAsFactors = FALSE))
  do.call(rbind, out)
}

# every key and column a header names, one place for the check and the fit
.ch_covered <- function(frame, keys, must) {
  got <- unlist(lapply(seq_len(nrow(frame)), function(i) .ch_cell_keys(frame$span[i], frame$cols[i], frame$text[i], keys)))
  cols <- trimws(unlist(strsplit(frame$cols[!is.na(frame$cols)], "|", fixed = TRUE)))
  unique(c(got, must[must %in% cols]))
}

# What a header lacks for its table: the column variables (`keys`) no line
# names and the `must` columns (the risk difference) no cell sits on; a
# character vector, none when the header fits.  Lines in excess are
# not a misfit.
.tr_header_misfits <- function(frame, keys, must = character()) {
  need <- c(keys, must)
  need[!need %in% .ch_covered(frame, keys, must)]
}

# The header of a template report as the resolver made it: its keys (the
# column variables), the columns it must have a cell on, the columns that are
# not on the page (a Total off, the risk difference off), and the automatic
# cells.  Kept on the resolved report by .tr_resolve().
.tr_col_header_info <- function(env, report = FALSE) {
  if (is.null(env[["col_header_keys"]]) && is.null(env[["col_header_auto"]])) return(NULL)
  chr <- function(k) {
    v <- env[[k]]
    v <- if (is.null(v) || inherits(v, "tfl_unset")) character() else as.character(unlist(v))
    v[!is.na(v) & nzchar(v)]
  }
  keys <- chr("col_header_keys")
  must <- chr("col_header_must")
  use <- .ch_use(if ("col_header" %in% attr(env, "removed")) tfl_unset() else env[["col_header"]],
                 env[["col_header_auto"]], keys, must, report)
  list(keys = keys, must = must, off = chr("col_header_off"),
       automatic = env[["col_header_auto"]], source = use$source, used = use$cells,
       # (the template's own default header gave way: what it lacks)
       fell_back = if (!report && length(use$missing)) use$missing else character())
}

# The one decision of which header a report uses (SR1400, SR1402): the cells
# it has (the report's col_header, else the template's default, a child's
# too) when they name every column variable (keys) and column (must), else
# the automatic cells.  A header the REPORT writes is used as it is: what it
# lacks is its misfit, which stops (.tr_check_header_fit()).  The program, the
# check and the three functions all read this.
.ch_use <- function(cells, auto, keys, must, report) {
  chr <- function(v) {
    v <- if (is.null(v) || inherits(v, "tfl_unset")) character() else as.character(unlist(v))
    v[!is.na(v) & nzchar(v)]
  }
  # `!unset`: the argument is taken away, so the header goes (no cells), as any argument's
  if (inherits(cells, "tfl_unset")) return(list(cells = NULL, source = "removed", missing = character()))
  if (is.null(cells) || !length(cells)) {
    return(list(cells = auto, source = "automatic", missing = character()))
  }
  keys <- chr(keys)
  must <- chr(must)
  miss <- if (length(keys) || length(must)) .tr_header_misfits(.ch_frame(cells), keys, must) else character()
  if (length(miss) && !report) return(list(cells = auto, source = "automatic", missing = miss))
  list(cells = cells, source = if (report) "report" else "template", missing = miss)
}

# the header cells of the plan_col_header card of a resolved report (its first)
.ch_card_header <- function(o) {
  for (it in unclass(o)[["content"]]) {
    if (.card_has_editor(.schema_fn_name(unclass(it)[["fn"]]), "header_lines")) return(unclass(it)[["args"]][["header"]])
  }
  NULL
}

# ---- the three functions (SR1399 to SR1401) -------------------------------

# the header cells and the table's facts of a report resolved without its own
# col_header, or NULL when its template has no col_header
.ch_resolved <- function(report, template, study, drop = TRUE) {
  if (is.character(report) && length(report) == 1L) report <- .series_read_yaml(report)
  if (is.null(template) && inherits(report, "tfl_output") && inherits(study, "tfl_study_spec")) {
    # (a study's report: the fold its other readers have; `col_header: ~` is none, left as it is)
    given <- report$template$args[["col_header"]]
    if (drop && !is.null(given)) report$template$args <- report$template$args[names(report$template$args) != "col_header"]
    o <- .tr_resolve_of(report, study)
  } else {
    if (inherits(report, "tfl_output")) report <- .output_to_list(report)
    if (inherits(study, "tfl_study_spec")) study <- .tr_study_of(study)
    given <- report$template[["col_header"]]
    if (drop && !is.null(report$template)) report$template[["col_header"]] <- NULL
    o <- .tr_resolve(report, template, study)
  }
  info <- attr(o, "col_header")
  # (the header the derive made, wherever the template hands it: a plan_col_header card
  # or a content function's own argument; not the first card, which a parent may bring)
  if (!is.null(info)) info$auto <- info$used %||% .ch_card_header(o)
  list(output = o, info = info, given = given)
}

#' The automatic column header of a table report
#'
#' The cells of the header the template makes for the report's own arguments
#' (the columns it is split by, `worst_var`, `event_count`, `ref_group`, `total`):
#' what `col_header` is when it is absent or `~`.  A template's own default
#' header (a child template's) is that header while it has a line for each
#' column of the report; one that has not gives way to the automatic header.
#' Read from the template, no data needed.  A template with no `col_header`,
#' or with no automatic header, is an error.
#'
#' @param report A table report (a list as a report file reads, or its file).
#' @param template The template's name; `NULL` for the report's own.
#' @param study A study (as [tfl_template_resolve()] takes it): a folder, a
#'   `study.yml` file, a plain list, or a study spec (what
#'   [tfl_read_study_spec()] gives).
#' @return A data frame of eight text columns (`line`, `cols`, `span`, `text`,
#'   `align`, `bold`, `border_top`, `border_bottom`), `NA` where a cell sets
#'   none.  Attribute `"lines"`: a data frame (`line`, `variable`), the column
#'   variable each line stands for (`NA` for none; `risk_diff` for the risk
#'   difference's line); the same answer the check of an edited header
#'   gives.  Attribute `"keys"`: the column variables of the table,
#'   outer first (what `{col1}`, `{col2}` ... stand for; no `risk_diff`, no
#'   Total).
#' @seealso [tfl_col_header_unedited()], [tfl_col_header_fit()]
#' @examples
#' report <- list(id = "T-1", kind = "table", template = list(
#'   name = "tflspec_v1/t_summary", population = "SAF", by = "TRT01A",
#'   continuous = "AGE"))
#' header <- tfl_col_header_auto(report, study = list(settings = list()))
#' header[, c("line", "cols", "span", "text")]
#' @export
tfl_col_header_auto <- function(report, template = NULL, study = NULL) {
  r <- .ch_resolved(report, template, study)
  .ch_auto(r$output, r$info)
}

.ch_auto <- function(o, info) {
  if (is.null(info)) .ch_no_info("tfl_col_header_auto", list(output = o))
  fr <- .ch_frame(info$auto)
  fr <- fr[order(suppressWarnings(as.numeric(fr$line)), seq_len(nrow(fr))), , drop = FALSE]
  rownames(fr) <- NULL
  attr(fr, "lines") <- .ch_lines(fr, info$keys, info$must)
  attr(fr, "keys") <- info$keys
  fr
}

#' Is a report's column header the automatic one?
#'
#' TRUE when `col_header` is absent, `~`, or its cells equal the automatic
#' header of the report's current arguments; FALSE for an edited one, or one
#' taken away (`!unset`).  A template with no `col_header` is an error.
#'
#' @inheritParams tfl_col_header_auto
#' @return `TRUE` or `FALSE`.
#' @seealso [tfl_col_header_auto()], [tfl_col_header_fit()]
#' @examples
#' report <- list(id = "T-1", kind = "table", template = list(
#'   name = "tflspec_v1/t_summary", population = "SAF", by = "TRT01A",
#'   continuous = "AGE"))
#' study <- list(settings = list())
#' tfl_col_header_unedited(report, study = study)
#' # with a header of your own
#' report$template$col_header <- list(
#'   list(line = "1", cols = "row_label", text = "Arm"),
#'   list(line = "1", cols = ".values", span = "each", text = "{col}"))
#' tfl_col_header_unedited(report, study = study)
#' @export
tfl_col_header_unedited <- function(report, template = NULL, study = NULL) {
  r <- .ch_resolved(report, template, study)
  if (is.null(r$info)) .ch_no_info("tfl_col_header_unedited", r)
  # (`!unset`: the header is taken away, so it is not the automatic one)
  if (inherits(r$given, "tfl_unset")) return(FALSE)
  if (is.null(r$given) || length(r$given) == 0L) return(TRUE)
  .ch_same(.ch_frame(r$given), .ch_frame(r$info$auto))
}

# two headers' cells the same, whatever the lines are called ("1" or 1), NA or
# an unset style key
.ch_same <- function(a, b) {
  norm <- function(f) {
    f <- f[order(suppressWarnings(as.integer(f$line)), seq_len(nrow(f))), , drop = FALSE]
    f$line <- as.character(suppressWarnings(as.integer(f$line)))
    # (a cell with no text, `text: ''`, is one whose text is not written)
    f[] <- lapply(f, function(v) ifelse(v %in% "", NA_character_, v))
    rownames(f) <- NULL
    f
  }
  identical(norm(a), norm(b))
}

#' Fit an edited column header to a report's arguments
#'
#' For an edited `col_header` and the report as it is now (its new arguments):
#' the header made to fit them.  A line that remains keeps its
#' texts; a column variable with no line (a `by` added, `worst_var` or
#' `event_count` turned on) gets the automatic line, after the line of the
#' variable before it; the line of a variable that has gone is taken out; the
#' risk difference's cell is added when it is on and taken out when it is off;
#' cells on a column that is not on the page (a Total turned off) are taken
#' out.  Lines are numbered again.  A header that is absent or `~` gives the
#' automatic header of the new arguments.
#'
#' @inheritParams tfl_col_header_auto
#' @param was The report before the change (as `report` is given), or `NULL`.
#'   With it, when a column variable of `was` is no longer there, a column
#'   variable that two lines now name loses one of them: the line that is
#'   still exactly as an automatic header writes it (nothing of the user's in
#'   it), and when both or neither are, the line that belonged to the variable
#'   that has gone.  The variable that has gone is named in `removed`.  A header
#'   with two such lines on purpose is not touched while no variable goes.
#' @return A list: `header` (the cells, as [tfl_col_header_auto()] returns them,
#'   with the attributes `"lines"` and `"keys"`), `added` and `removed` (the variables or
#'   columns whose line or cell was added or taken out, in order).  A header
#'   taken away (`!unset`) gives a `header` of no rows, without the
#'   attributes.  A template with no `col_header` is an error.
#' @seealso [tfl_col_header_auto()], [tfl_col_header_unedited()]
#' @examples
#' report <- list(id = "T-1", kind = "table", template = list(
#'   name = "tflspec_v1/t_summary", population = "SAF", by = "TRT01A",
#'   continuous = "AGE", col_header = list(
#'     list(line = "1", cols = "row_label", text = "Parameter"),
#'     list(line = "1", cols = ".values", span = "each", text = "{col}"))))
#' # a second column variable is added: the first one gets a line of its own
#' report$template$by <- c("TRT01A", "SEX")
#' fit <- tfl_col_header_fit(report, study = list(settings = list()))
#' fit$header[, c("line", "cols", "span", "text")]
#' fit$added
#' @export
tfl_col_header_fit <- function(report, template = NULL, study = NULL, was = NULL) {
  r <- .ch_resolved(report, template, study)
  if (is.null(r$info)) .ch_no_info("tfl_col_header_fit", r)
  # (`!unset`: the header is taken away, no cells)
  if (inherits(r$given, "tfl_unset")) {
    return(list(header = .ch_frame(list()), added = character(), removed = character()))
  }
  auto <- .ch_frame(r$info$automatic %||% r$info$auto)
  if (is.null(r$given) || length(r$given) == 0L) {
    return(list(header = .ch_auto(r$output, r$info), added = character(), removed = character()))
  }
  old <- NULL
  if (!is.null(was)) {
    w <- .ch_resolved(was, template, study)
    if (!is.null(w$info)) {
      old <- list(keys = w$info$keys, must = w$info$must, auto = .ch_frame(w$info$automatic %||% w$info$auto))
    }
  }
  .ch_fit(.ch_frame(r$given), auto, r$info$keys, r$info$must, r$info$off, old)
}

# E (the edited header) fitted to the new arguments: auto (their automatic
# header), keys, must, off.  Lines are held as numbers while cells are put in
# (a new line between two: n + 0.5), then numbered 1, 2, ... again.
.ch_fit <- function(E, auto, keys, must, off, was = NULL) {
  added <- removed <- character()
  parts <- function(cols) if (is.na(cols)) character() else trimws(unlist(strsplit(cols, "|", fixed = TRUE)))
  value_of <- function(p) sub("^.*=\\s*", "", p[grepl("=", p, fixed = TRUE)])
  E$line <- as.character(suppressWarnings(as.numeric(E$line)))
  # (1) cells on a column that is not on the page: out
  gone <- vapply(E$cols, function(cc) { p <- parts(cc); any(p %in% off) || any(value_of(p) %in% off) }, NA)
  if (any(gone)) {
    removed <- c(removed, unique(unlist(lapply(E$cols[gone], function(cc) {
      p <- parts(cc); p <- c(p, value_of(p)); p[p %in% off] }))))
    E <- E[!gone, , drop = FALSE]
  }
  # (2) a cell that names a key that is no key now (a variable that has gone): out; a line
  # left with a row-label cell that has text is the leaf line, and the automatic leaf line's
  # value cells take the place of the cells that went; a line left with nothing is out
  cell_gone <- function(f) {
    vapply(seq_len(nrow(f)), function(i) {
      sp <- f$span[i]; p <- parts(f$cols[i])
      kv <- trimws(sub("=.*$", "", p[grepl("=", p, fixed = TRUE)]))
      bad <- c(if (!is.na(sp) && !sp %in% c("each", "")) sp, kv)
      length(setdiff(bad, keys)) > 0L
    }, NA)
  }
  cg <- cell_gone(E)
  if (any(cg)) {
    for (l in unique(E$line[cg])) {
      f <- E[E$line %in% l, , drop = FALSE]
      g <- cell_gone(f)
      removed <- c(removed, setdiff(unique(unlist(lapply(which(g), function(i) {
        p <- parts(f$cols[i]); c(f$span[i], trimws(sub("=.*$", "", p[grepl("=", p, fixed = TRUE)]))) }))), c(keys, "each", NA)))
      rest <- f[!g, , drop = FALSE]
      E <- E[!E$line %in% l, , drop = FALSE]
      keep_row <- nrow(rest) && all(rest$cols %in% "row_label") && any(!is.na(rest$text))
      if (keep_row) {
        aa <- .ch_lines(auto, keys, must)
        leaf <- aa$line[is.na(aa$variable)]
        leaf <- leaf[length(leaf)]
        extra <- auto[auto$line %in% leaf & !auto$cols %in% "row_label", , drop = FALSE]
        extra$line <- l
        E <- rbind(E, rest, extra)
      } else if (nrow(rest) && !all(rest$cols %in% "row_label")) {
        E <- rbind(E, rest)
      }
    }
  }
  # (2b) with the report as it was: a variable that went leaves a column variable named by two
  # lines; one of them goes (R/col_header.R, .ch_two_lines())
  if (!is.null(was) && length(setdiff(was$keys, keys))) {
    two <- .ch_two_lines(E, keys, must, was, auto)
    if (length(two$lines)) {
      E <- E[!E$line %in% two$lines, , drop = FALSE]
      removed <- c(removed, setdiff(two$gone, removed))
    }
  }
  # (3) a key no line names: its automatic line, after the line of the key before it
  al <- .ch_lines(auto, keys, must)
  for (k in keys) {
    if (k %in% .ch_covered(E, keys, must)) next
    src <- al$line[al$variable %in% k]
    if (!length(src)) next
    add <- auto[auto$line %in% src[1L], , drop = FALSE]
    j <- match(k, keys)
    prev <- NA_character_
    if (j > 1L && nrow(E)) {
      el <- .ch_lines(E, keys, must)
      pl <- el$line[el$variable %in% keys[seq_len(j - 1L)]]
      if (length(pl)) prev <- pl[length(pl)]
    }
    add$line <- as.character(if (is.na(prev)) min(0.5, suppressWarnings(min(as.numeric(E$line))) - 0.5) else as.numeric(prev) + 0.5)
    E <- rbind(E, add)
    added <- c(added, k)
  }
  # (4) a `must` column no cell sits on: the automatic cells on it, on the last line they can
  for (m in must) {
    if (m %in% unlist(lapply(E$cols, parts))) next
    add <- auto[vapply(auto$cols, function(cc) m %in% parts(cc), NA), , drop = FALSE]
    if (!nrow(add)) next
    add$line <- as.character(min(as.numeric(add$line), suppressWarnings(max(as.numeric(E$line)))))
    E <- rbind(E, add)
    added <- c(added, m)
  }
  # (5) the lines numbered again; the cells keep their order within a line
  ln <- as.numeric(E$line)
  E <- E[order(ln, seq_len(nrow(E))), , drop = FALSE]
  E$line <- as.character(match(sort(ln), sort(unique(ln))))
  rownames(E) <- NULL
  attr(E, "lines") <- .ch_lines(E, keys, must)
  attr(E, "keys") <- keys
  list(header = E, added = added, removed = removed)
}

# The lines that go when a column variable has gone (`was`: the old keys, must and
# automatic cells): for each new key named by two lines, the one that is still exactly
# an automatic line of the old or the new arguments (nothing of the user's in it); with
# both or neither so, the line that belonged to a variable that has gone.  `lines`: the
# line numbers to take out; `gone`: the variables that went.
.ch_two_lines <- function(E, keys, must, was, auto) {
  gone <- setdiff(was$keys, keys)
  newl <- .ch_lines(E, keys, must)
  oldl <- .ch_lines(E, was$keys, was$must)
  cells_of <- function(f, l) {
    x <- f[f$line %in% l, setdiff(names(f), "line"), drop = FALSE]
    rownames(x) <- NULL
    x
  }
  autos <- list()
  for (a in list(auto, was$auto)) for (l in unique(a$line)) autos[[length(autos) + 1L]] <- cells_of(a, l)
  untouched <- function(l) any(vapply(autos, function(x) identical(x, cells_of(E, l)), NA))
  out <- character()
  for (k in keys) {
    ls <- unique(newl$line[newl$variable %in% k])
    ls <- setdiff(ls, out)
    if (length(ls) < 2L) next
    un <- vapply(ls, untouched, NA)
    by_gone <- function(cand) {
      was_gone <- vapply(cand, function(l) any(oldl$variable[oldl$line %in% l] %in% gone), NA)
      cand[was_gone][seq_len(min(1L, sum(was_gone)))]
    }
    pick <- if (sum(un) == 1L) ls[un] else if (sum(un) == length(ls)) {
      # (all untouched: the line the NEW automatic header does not have in that form goes;
      # if that does not tell them apart, the line of the variable that has gone)
      new_auto <- list()
      for (l in unique(auto$line)) new_auto[[length(new_auto) + 1L]] <- cells_of(auto, l)
      in_new <- vapply(ls, function(l) any(vapply(new_auto, function(x) identical(x, cells_of(E, l)), NA)), NA)
      if (sum(!in_new) == 1L) ls[!in_new] else by_gone(ls)
    } else by_gone(ls)
    out <- c(out, pick)
  }
  list(lines = out, gone = gone)
}

# The header the report wrote, edited, must fit its table: every
# column variable has a line that names it and the risk difference a cell.  A
# header that is absent, `~` or the automatic one is not checked (it fits).
# More lines than needed are not an error.  The one place the stop sits.
.tr_check_header_fit <- function(env, given, template, who, default = NULL) {
  # (only a header the report writes stops; a template's own gives way to the automatic one)
  if (!"col_header" %in% names(given) || is.null(env[["col_header"]]) || !length(env[["col_header"]]) ||
      inherits(env[["col_header"]], "tfl_unset")) {
    return(invisible())
  }
  keys <- as.character(unlist(env[["col_header_keys"]]))
  must <- as.character(unlist(env[["col_header_must"]]))
  keys <- keys[!is.na(keys) & nzchar(keys)]
  must <- must[!is.na(must) & nzchar(must)]
  if (!length(keys) && !length(must)) return(invisible())
  miss <- .tr_header_misfits(.ch_frame(env[["col_header"]]), keys, must)
  if (!length(miss)) return(invisible())
  # (where `~` goes back to: the template's header when it fits, else the automatic one)
  dflt <- tryCatch(.tr_fill(default, env[setdiff(names(env), "col_header")]), error = function(e) NULL)
  own <- length(dflt) > 0L && !length(.tr_header_misfits(.ch_frame(dflt), keys, must))
  stop(who, ": ", template, "'s col_header has no line for ", paste(miss, collapse = ", "),
       ". Write a ~ (or leave col_header out) for ", if (own) "the template's header" else "the automatic header",
       ", which has one, or add a cell that names ", if (length(miss) == 1L) "it" else "them",
       " (a span of its name, or {col} in the text).", call. = FALSE)
}

# tfl_check_spec(): a template's own header (a child's default) that has no
# line for a column variable of the report gives way to the automatic one --
# a note, no error: which template, which line is missing.  Only a definition
# with a default col_header resolves the report again.
.tpl_header_note_rows <- function(def, o, study, id, template) {
  dflt <- def$params[["col_header"]]$default
  if (is.null(dflt) || !length(dflt)) return(.check_rows())
  res <- tryCatch(.tr_resolve(.output_to_list(o), study = .tr_study_of(study)), error = function(e) NULL)
  miss <- attr(res, "col_header")$fell_back
  if (!length(miss)) return(.check_rows())
  .check_rows(output_id = id, part = "template", item = paste0(template, ": params: col_header"),
              level = "note", message = sprintf(paste0(
                "the template's col_header has no line for %s, so the report gets the automatic header. ",
                "Write a col_header of the report with a line for it to keep a header of your own."),
                paste(miss, collapse = ", ")))
}

# a template with no `col_header`, or with one and no automatic header (derive: col_header_auto)
.ch_no_info <- function(fn, r) {
  has <- "col_header" %in% names(attr(r$output, "args"))
  stop(fn, "(): ", if (has) paste0("the template ", attr(r$output, "template") %||% "", " gives no automatic header (derive: col_header_auto).")
       else "the template has no `col_header`.", call. = FALSE)
}
