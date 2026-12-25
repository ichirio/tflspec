# ============================================================================
#  tfl_check_spec(): a condition's value that is not in the data (SR1497)
# ============================================================================
#
#  Spec 1-10-17-6 (SR1497); the check's rule is K36 (SR1506, chapter 5).
#  A condition (a data row's `where`, a template's default too, an analysis's `where`, the condition rows of t_event's `events`)
#  that compares a variable with text values the data does not have and the
#  variable's code list (the report's, else the study's) does not list keeps
#  no row, and nobody says why: `AEREL %in% c("Y", "RELATED")` where the data
#  says "POSSIBLE".  A warning, not an error, and only where the check is
#  sure:
#    - `==`, `!=` and `%in%` (also under a `!`) of a variable and text
#      values; any other form is left alone;
#    - the variable is a column of the dataset the condition runs on, and
#      no step of the report makes or brings it (derive, then, code, join,
#      add): else the data's values are not the condition's;
#    - with several values, only when none is known;
#    - not for "Y" when the data has only "N" and blanks: a flag nobody
#      has set is a plain 0;
#    - no data given to the check: nothing (the code list alone does not
#      decide).
#  The row's fields, kept for tfl_check_findings() (R/check_findings.R), are
#  the review's columns: the report (`output_id`), the step (`sheet`), the
#  row's id (`row`), the key the condition stands in (`field`) and, in `args`,
#  the condition, the variable, the values unknown and the values there are,
#  with the fixed sentence `template`.

# The comparisons of a condition (R text) of a variable with text values: a
# list of list(var, values, op, text) in the order they stand; the parts that
# are not this form are not read.  The one reader of such comparisons (the
# labels check, R/ard_spec.R, reads it too).
.where_compares <- function(where) {
  e <- tryCatch(parse(text = where, keep.source = FALSE), error = function(err) NULL)
  out <- list()
  lit <- function(y) {
    if (is.character(y) && length(y) == 1L) return(y)
    if (is.call(y) && identical(y[[1L]], as.name("c")) && length(y) > 1L) {
      v <- lapply(as.list(y)[-1L], function(z) if (is.character(z) && length(z) == 1L) z)
      if (!any(vapply(v, is.null, NA))) return(unlist(v, use.names = FALSE))
    }
    NULL
  }
  walk <- function(x) {
    if (!is.call(x)) return(invisible())
    op <- if (is.name(x[[1L]])) as.character(x[[1L]]) else ""
    if (op %in% c("==", "!=", "%in%") && length(x) == 3L) {
      sides <- if (op == "%in%") list(c(2L, 3L)) else list(c(2L, 3L), c(3L, 2L))
      for (k in sides) {
        v <- x[[k[1L]]]
        val <- lit(x[[k[2L]]])
        if (is.name(v) && !is.null(val)) {
          out[[length(out) + 1L]] <<- list(var = as.character(v), values = val, op = op,
                                           text = paste(deparse(x, width.cutoff = 500L), collapse = " "))
          break
        }
      }
    }
    for (y in as.list(x)[-1L]) walk(y)
  }
  for (ex in as.list(e)) walk(ex)
  out
}

# The codes of a code list as the report or the study writes it (a list of
# rows with `value`, a character vector, named by its codes or not); NULL
# when it does not read (a reference not followed: nothing is said then)
.where_list_codes <- function(cl) {
  if (is.null(cl)) return(NULL)
  tryCatch({
    v <- .cl_values(cl)
    if (length(v) == length(cl)) v else NULL
  }, error = function(e) NULL)
}

# The values of a column as text, blanks and NA left out; NULL when the
# column is not text (a number, a date: a text value is no comparison of it)
.where_data_values <- function(col) {
  if (!is.character(col) && !is.factor(col)) return(NULL)
  v <- unique(as.character(col))
  v[!is.na(v) & nzchar(trimws(v))]
}

# `v` as one text, at most `cap` of them, the rest counted
.where_values_text <- function(v, cap = 8L) {
  q <- paste0("\"", utils::head(v, cap), "\"", collapse = ", ")
  if (length(v) > cap) sprintf("%s and %d more", q, length(v) - cap) else q
}

# The fixed sentence of the row; its four values in order
.where_value_template <- paste0(
  "`%s`: the data and the code list of %s have no %s. The values there are %s. ",
  "Change it with `where` in the report.")

# The check's rows.  `outs`: the reports as read, for their own code lists
# and the key a condition stands in
.check_where_values_rows <- function(study, adam, ids, outs, get_df = NULL) {
  if (is.null(adam) || isFALSE(adam) || is.null(study$dir) || !length(ids)) return(.check_rows())
  get_df <- get_df %||% .ne_na_reader(study, adam)
  if (is.null(get_df)) return(.check_rows())
  x <- tryCatch(suppressMessages(suppressWarnings(.check_ard_spec(study))),
                error = function(e) NULL)
  if (is.null(x)) return(.check_rows())
  ad <- .adata_sheet(x)
  cand <- .check_condition_cands(x, ids, study_rows = FALSE, conditions = TRUE)
  cand <- Filter(function(cd) cd$src %in% c("data", "analysis", "condition") && !is.na(cd$output_id), cand)
  # (each variable's values once a check, whatever the number of reports)
  seen <- new.env(parent = emptyenv())
  values_of <- function(dataset, var) {
    key <- paste(toupper(dataset), var)
    if (is.null(seen[[key]])) {
      df <- get_df(dataset)
      seen[[key]] <- list(if (is.data.frame(df) && var %in% names(df)) .where_data_values(df[[var]]))
    }
    seen[[key]][[1L]]
  }
  # (what a report's own steps make or bring: a column they touch is not the dataset's)
  touched <- function(oid) {
    d <- .adata_of(ad, oid)
    paste(unlist(d[intersect(c("add", "derive", "then", "code", "join"), names(d))]), collapse = "\n")
  }
  rows <- list(.check_rows())
  for (cd in cand) {
    cmp <- .where_compares(cd$where)
    if (!length(cmp)) next
    own <- touched(cd$output_id)
    for (m in cmp) {
      vals <- m$values[!is.na(m$values) & nzchar(trimws(m$values))]
      if (!length(vals) || length(vals) != length(m$values)) next
      if (grepl(paste0("(^|[^A-Za-z0-9._])", gsub(".", "[.]", m$var, fixed = TRUE), "([^A-Za-z0-9._]|$)"), own)) next
      there <- values_of(cd$dataset, m$var)
      if (is.null(there) || !length(there)) next
      o <- outs[[cd$output_id]]
      cl <- if (!is.null(o$codelists[[m$var]])) o$codelists[[m$var]] else study$codelists[[m$var]]
      codes <- if (is.null(cl)) character() else .where_list_codes(cl)
      if (is.null(codes)) next
      if (any(vals %in% c(there, codes))) next
      if ("Y" %in% vals && all(there %in% "N")) next
      shown <- unique(c(there, setdiff(codes, there)))
      args <- c(m$text, m$var, .where_values_text(vals), .where_values_text(shown))
      key <- .where_key(o, m$text)
      dat <- cd$src == "data"
      msg <- paste0(cd$output_id, ": ", do.call(sprintf, c(list(.where_value_template), as.list(args))))
      row <- .check_rows(output_id = cd$output_id, part = "ard", item = paste(cd$tag, "/ where"),
                         level = "warning", message = msg, rule = "K36")
      .check_run$fields[[.check_field_key(row)]] <- list(
        template = .where_value_template, args = args,
        sheet = if (dat) "analysis_data" else "analyses", row = cd$row, field = key)
      rows[[length(rows) + 1L]] <- row
    }
  }
  out <- do.call(rbind, rows)
  out[!duplicated(out$message), , drop = FALSE]
}

# The key of the report's template a condition stands in: the argument whose
# text holds the comparison, `where` when the report does not write it (the
# template's default, or a part the template makes)
.where_key <- function(o, text) {
  flat <- function(x) gsub("[[:space:]]", "", paste(unlist(x, use.names = FALSE), collapse = " "))
  tp <- o$template$args
  want <- gsub("[[:space:]]", "", text)
  for (nm in setdiff(names(tp), "name")) {
    if (grepl(want, flat(tp[[nm]]), fixed = TRUE)) return(nm)
  }
  "where"
}
