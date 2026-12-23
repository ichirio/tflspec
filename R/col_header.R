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
# for a line of none; the one answer of the check (SR1402) and of the screen.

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

# a header's lines: for each line (in order) the column variable it stands for
# (the first key a cell of it names, in the keys' order) or the column it is
# for (a `must` column, the risk difference), else NA
.ch_lines <- function(frame, keys, must = character()) {
  lines <- unique(frame$line)
  lines <- lines[order(suppressWarnings(as.integer(lines)))]
  var <- vapply(lines, function(l) {
    f <- frame[frame$line %in% l, , drop = FALSE]
    hit <- unique(unlist(lapply(seq_len(nrow(f)), function(i) .ch_cell_keys(f$span[i], f$cols[i], f$text[i], keys))))
    hit <- keys[keys %in% hit]
    if (length(hit)) return(hit[1L])
    m <- must[must %in% unlist(strsplit(f$cols, "|", fixed = TRUE))]
    if (length(m)) m[1L] else NA_character_
  }, "")
  data.frame(line = lines, variable = unname(var), stringsAsFactors = FALSE)
}

# every key and column a header names, one place for the check and the fit
.ch_covered <- function(frame, keys, must) {
  got <- unlist(lapply(seq_len(nrow(frame)), function(i) .ch_cell_keys(frame$span[i], frame$cols[i], frame$text[i], keys)))
  cols <- trimws(unlist(strsplit(frame$cols[!is.na(frame$cols)], "|", fixed = TRUE)))
  unique(c(got, must[must %in% cols]))
}

# What a header lacks for its table: the column variables (`keys`) no line
# names and the `must` columns (the risk difference) no cell sits on; a
# character vector, none when the header fits (SR1402).  Lines in excess are
# not a misfit.
.tr_header_misfits <- function(frame, keys, must = character()) {
  need <- c(keys, must)
  need[!need %in% .ch_covered(frame, keys, must)]
}

# The header of a template report as the resolver made it: its keys (the
# column variables), the columns it must have a cell on, the columns that are
# not on the page (a Total off, the risk difference off), and the automatic
# cells.  Kept on the resolved report by .tr_resolve().
.tr_col_header_info <- function(env) {
  if (is.null(env[["col_header_keys"]]) && is.null(env[["col_header_auto"]])) return(NULL)
  chr <- function(k) {
    v <- env[[k]]
    v <- if (is.null(v) || inherits(v, "tfl_unset")) character() else as.character(unlist(v))
    v[!is.na(v) & nzchar(v)]
  }
  list(keys = chr("col_header_keys"), must = chr("col_header_must"), off = chr("col_header_off"))
}

# the header cells of the plan_col_header card of a resolved report: the
# first card of that name, wherever the content keeps it
.ch_card_header <- function(o) {
  find <- function(x) {
    if (!is.list(x)) return(NULL)
    if (!is.null(names(x)) && "plan_col_header" %in% names(x)) return(x[["plan_col_header"]])
    for (e in x) { r <- find(e); if (!is.null(r)) return(r) }
    NULL
  }
  card <- find(unclass(o)[["content"]])
  card[["header"]]
}

# ---- the three functions (SR1399 to SR1401) -------------------------------

# the header cells and the table's facts of a report resolved without its own
# col_header, or NULL when its template has no col_header
.ch_resolved <- function(report, template, study, drop = TRUE) {
  if (is.character(report) && length(report) == 1L) report <- .series_read_yaml(report)
  if (inherits(report, "tfl_output")) report <- .output_to_list(report)
  given <- report$template[["col_header"]]
  if (drop && !is.null(report$template)) report$template[["col_header"]] <- NULL
  o <- .tr_resolve(report, template, study)
  info <- attr(o, "col_header")
  if (!is.null(info)) info$auto <- .ch_card_header(o)
  list(output = o, info = info, given = given)
}

#' The automatic column header of a table report
#'
#' The cells of the header the template makes for the report's own arguments
#' (the columns it is split by, `worst_var`, `event_count`, `risk_diff`, `total`):
#' what `col_header` is when it is absent or `~` (SR1400).  Read from the
#' template, no data needed.
#'
#' @param report A table report (a list as a report file reads, or its file).
#' @param template The template's name; `NULL` for the report's own.
#' @param study A study (as [tfl_template_resolve()] takes it).
#' @return A data frame of eight text columns (`line`, `cols`, `span`, `text`,
#'   `align`, `bold`, `border_top`, `border_bottom`), `NA` where a cell sets
#'   none.  Attribute `"lines"`: a data frame (`line`, `variable`), the column
#'   variable each line stands for (`NA` for none; `risk_diff` for the risk
#'   difference's line); the same answer the check of an edited header
#'   (SR1402) gives.
#' @seealso [tfl_col_header_unedited()], [tfl_col_header_fit()]
#' @export
tfl_col_header_auto <- function(report, template = NULL, study = NULL) {
  r <- .ch_resolved(report, template, study)
  .ch_auto(r$output, r$info)
}

.ch_auto <- function(o, info) {
  if (is.null(info)) stop("tfl_col_header_auto(): the template has no `col_header`.", call. = FALSE)
  fr <- .ch_frame(info$auto)
  attr(fr, "lines") <- .ch_lines(fr, info$keys, info$must)
  fr
}

#' Is a report's column header the automatic one?
#'
#' TRUE when `col_header` is absent, `~`, or its cells equal the automatic
#' header of the report's current arguments (SR1401); FALSE for an edited one.
#'
#' @inheritParams tfl_col_header_auto
#' @return `TRUE` or `FALSE`.
#' @seealso [tfl_col_header_auto()], [tfl_col_header_fit()]
#' @export
tfl_col_header_unedited <- function(report, template = NULL, study = NULL) {
  r <- .ch_resolved(report, template, study)
  if (is.null(r$info)) stop("tfl_col_header_unedited(): the template has no `col_header`.", call. = FALSE)
  if (is.null(r$given) || length(r$given) == 0L) return(TRUE)
  .ch_same(.ch_frame(r$given), .ch_frame(r$info$auto))
}

# two headers' cells the same, whatever the lines are called ("1" or 1), NA or
# an unset style key
.ch_same <- function(a, b) {
  norm <- function(f) {
    f <- f[order(suppressWarnings(as.integer(f$line)), seq_len(nrow(f))), , drop = FALSE]
    f$line <- as.character(suppressWarnings(as.integer(f$line)))
    rownames(f) <- NULL
    f
  }
  identical(norm(a), norm(b))
}

#' Fit an edited column header to a report's arguments
#'
#' For an edited `col_header` and the report as it is now (its new arguments):
#' the header made to fit them (SR1401, SR1402).  A line that remains keeps its
#' texts; a column variable with no line (a `by` added, `worst_var` or
#' `event_count` turned on) gets the automatic line, after the line of the
#' variable before it; the line of a variable that has gone is taken out; the
#' risk difference's cell is added when it is on and taken out when it is off;
#' cells on a column that is not on the page (a Total turned off) are taken
#' out.  Lines are numbered again.  A header that is the automatic one (or
#' absent) is the automatic header of the new arguments.
#'
#' @inheritParams tfl_col_header_auto
#' @return A list: `header` (the cells, as [tfl_col_header_auto()] returns them,
#'   with the attribute `"lines"`), `added` and `removed` (the variables or
#'   columns whose line or cell was added or taken out, in order).
#' @seealso [tfl_col_header_auto()], [tfl_col_header_unedited()]
#' @export
tfl_col_header_fit <- function(report, template = NULL, study = NULL) {
  r <- .ch_resolved(report, template, study)
  if (is.null(r$info)) stop("tfl_col_header_fit(): the template has no `col_header`.", call. = FALSE)
  auto <- .ch_frame(r$info$auto)
  if (is.null(r$given) || length(r$given) == 0L) {
    return(list(header = .ch_auto(r$output, r$info), added = character(), removed = character()))
  }
  .ch_fit(.ch_frame(r$given), auto, r$info$keys, r$info$must, r$info$off)
}

# E (the edited header) fitted to the new arguments: auto (their automatic
# header), keys, must, off.  Lines are held as numbers while cells are put in
# (a new line between two: n + 0.5), then numbered 1, 2, ... again.
.ch_fit <- function(E, auto, keys, must, off) {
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
  # (2) a line that names a key that is no key now (a variable that has gone): out
  named <- function(f) {
    sp <- f$span[!is.na(f$span) & !f$span %in% c("each", "")]
    kv <- unlist(lapply(f$cols, function(cc) { p <- parts(cc); trimws(sub("=.*$", "", p[grepl("=", p, fixed = TRUE)])) }))
    unique(c(sp, kv))
  }
  for (l in unique(E$line)) {
    bad <- setdiff(named(E[E$line %in% l, , drop = FALSE]), keys)
    if (length(bad)) {
      removed <- c(removed, bad[1L])
      E <- E[!E$line %in% l, , drop = FALSE]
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
  list(header = E, added = added, removed = removed)
}

# The header the report wrote, edited, must fit its table (SR1402): every
# column variable has a line that names it and the risk difference a cell.  A
# header that is absent, `~` or the automatic one is not checked (it fits).
# More lines than needed are not an error.  The one place the stop sits.
.tr_check_header_fit <- function(env, given, template, who) {
  if (!"col_header" %in% names(given) || is.null(env[["col_header"]]) || !length(env[["col_header"]])) {
    return(invisible())
  }
  keys <- as.character(unlist(env[["col_header_keys"]]))
  must <- as.character(unlist(env[["col_header_must"]]))
  keys <- keys[!is.na(keys) & nzchar(keys)]
  must <- must[!is.na(must) & nzchar(must)]
  if (!length(keys) && !length(must)) return(invisible())
  miss <- .tr_header_misfits(.ch_frame(env[["col_header"]]), keys, must)
  if (!length(miss)) return(invisible())
  stop(who, ": ", template, "'s col_header has no line for ", paste(miss, collapse = ", "),
       ". Write a ~ (or leave col_header out) for the automatic header, which has one,",
       " or add a cell that names ", if (length(miss) == 1L) "it" else "them",
       " (a span of its name, or {col} in the text).", call. = FALSE)
}
