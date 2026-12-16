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

# A data row as the file says it, as the report holds it
.data_row_in <- function(e) {
  e <- .derive_map_in(e)
  if (!is.list(e) || inherits(e, "tfl_unset")) return(e)
  who <- paste0("data row ", as.character(unlist(e[["id"]]) %||% "?")[1L])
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
  one_text <- function(v) is.character(v) && length(v) == 1L && is.null(names(v)) && !is.na(v)
  if (one_text(e[["levels"]])) e[["levels"]] <- .levels_map(e[["levels"]])
  if (one_text(e[["join"]])) e[["join"]] <- .join_map(e[["join"]])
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
