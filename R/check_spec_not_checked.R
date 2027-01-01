# What a check could not work out is said once (R/check_spec.R): a row a
# report for each kind (a condition it could not run, K42; a break in the check's
# own code, K44), level "note", listing the checks that did not run and why -- a
# condition the check could not run (the error's words), or an error in the
# check's own code.  Before, such a check said nothing.  The row is added to
# what the checks say; no row that is said today is taken away or turned
# into a note.
#
# `.nc` holds the open call's list (NULL when closed): `.nc_open()` /
# `.nc_close()` bracket the data checks of tfl_check_spec(); `.nc_check()`
# runs one data check under its name, and a break in it is a break in the
# check's own code; `.n_keep()` (R/check_spec_n.R) records a condition it
# cannot run.

.nc <- new.env(parent = emptyenv())
.nc$items <- NULL
.nc$check <- NULL

.nc_open <- function() {
  .nc$items <- list()
  .nc$check <- NULL
  invisible(NULL)
}
.nc_close <- function() {
  .nc$items <- NULL
  .nc$check <- NULL
  invisible(NULL)
}

# the checks as the row names them (the same words in both languages: the
# row is one text; the app's own translation takes the words)
.nc_names <- c(
  ne_na = "values a condition with != drops",
  n = "N and the counts",
  n_subjects = "subjects per level",
  nest = "missing rows",
  subjects_by = "subjects_by columns",
  worst = "worst value",
  lsmeans = "groups of adjusted means",
  group_gone = "empty groups",
  no_term = "records with no term",
  apart = "tests of independent groups",
  partner = "order columns",
  groups = "group levels",
  param_text = "texts of PARAM",
  columns = "datasets and columns",
  no_codelist = "variables with no code list",
  where_values = "values of a condition",
  where_columns = "variables of a condition",
  where_dropped = "a template's own condition")

.nc_add <- function(kind, id, what = "", why = "", gone = NA_character_) {
  if (is.null(.nc$items)) return(invisible(NULL))
  .nc$items[[length(.nc$items) + 1L]] <- list(
    kind = kind, output_id = as.character(id %||% NA_character_)[1L],
    check = .nc$check %||% NA_character_, what = what, why = why, gone = gone)
  invisible(NULL)
}

# Runs one data check on `ids`.  What it breaks on is the check's own error,
# said in the report's row (not taken for a fault of the report).  One break
# would take the check from every report of the call, so the check is run
# again a report at a time: the report that breaks has the row, the others
# keep their findings.
.nc_check <- function(name, fn, ids) {
  was <- .nc$check
  .nc$check <- name
  on.exit(.nc$check <- was, add = TRUE)
  r <- tryCatch(fn(ids), error = function(e) e)
  if (!inherits(r, "error")) return(r)
  say <- function(e) gsub("\\s+", " ", conditionMessage(e))
  if (length(ids) < 2L) {
    .nc_add("own", if (length(ids) == 1L) ids else NA_character_, why = say(r))
    return(.check_rows())
  }
  parts <- lapply(ids, function(i) tryCatch(fn(i), error = function(e) {
    .nc_add("own", i, why = say(e))
    .check_rows()
  }))
  out <- do.call(rbind, parts)
  out[!duplicated(out), , drop = FALSE]
}

# The value of a condition on `df`, as the check runs it (R/known_eval.R: a
# condition made of known functions only, in an environment that holds them
# and nothing else); list(value, why): `why` is what stopped it, NULL when it
# ran.  A function that is not known is not run.
.nc_eval <- function(e, df) {
  if (!.known_ok(e)) {
    fns <- .known_unknown_fns(e)
    return(list(value = NULL, why = sprintf("it uses %s, which the check does not know",
                                              paste0("`", fns, "`", collapse = ", ")),
                gone = NA_character_))
  }
  why <- NULL; gone <- NA_character_
  v <- tryCatch(eval(e, .known_plain_data(df), .known_env()), error = function(err) {
    why <<- gsub("\\s+", " ", conditionMessage(err))
    m <- regmatches(why, regexec("object '([^']+)' not found", why))[[1L]]
    if (length(m) == 2L && !m[2L] %in% names(df)) gone <<- m[2L]
    NULL
  })
  list(value = v, why = why, gone = gone)
}

.nc_template_cond <- paste0(
  "Not checked: %s. The check could not run %s: %s. Preview the report to see whether it holds.")
.nc_template_own <- "An error in the check of %s (not a fault of the report): %s."

# one row a report with something not checked.  `rows` are the rows the
# checks said: a condition that names a column nowhere has its error row
# there already, naming the column (the note is not put beside it)
.nc_rows <- function(ids = character(), rows = NULL) {
  it <- .nc$items
  if (!length(it)) return(.check_rows())
  d <- do.call(rbind, lapply(it, function(x) data.frame(
    kind = x$kind, output_id = x$output_id, check = x$check, what = x$what, why = x$why,
    gone = x$gone %||% NA_character_, stringsAsFactors = FALSE)))
  # (the column the condition names that is nowhere: said already when an error row
  # of that report names it)
  said <- function(i) {
    if (is.na(d$gone[i]) || is.null(rows) || !nrow(rows)) return(FALSE)
    e <- rows[rows$level %in% "error" & rows$output_id %in% d$output_id[i], , drop = FALSE]
    any(grepl(d$gone[i], e$message, fixed = TRUE))
  }
  d <- d[!vapply(seq_len(nrow(d)), said, NA), , drop = FALSE]
  if (!nrow(d)) return(.check_rows())
  # (a break with no report of its own, when more than one was asked, is the study's)
  keys <- unique(d$output_id)
  out <- lapply(keys, function(id) {
    s <- d[(is.na(d$output_id) & is.na(id)) | (!is.na(d$output_id) & d$output_id %in% id), , drop = FALSE]
    s <- s[!duplicated(s[c("kind", "check", "what", "why")]), , drop = FALSE]
    cond <- s[s$kind == "condition", , drop = FALSE]
    own <- s[s$kind == "own", , drop = FALSE]
    nm <- unique(stats::na.omit(unname(.nc_names[cond$check])))
    checks <- if (length(nm)) paste(nm, collapse = ", ") else "some checks"
    conds <- paste(unique(cond$what), collapse = "; ")
    why <- paste(unique(cond$why), collapse = "; ")
    ownwhat <- vapply(seq_len(nrow(own)), function(i) .nc_names[[own$check[i]]] %||% own$check[i], "")
    # (one row for each kind, each with a sentence an app can translate: its template and its values)
    one <- function(tpl, args, rule = "K42") {
      msg <- do.call(sprintf, c(list(tpl), as.list(args)))
      row <- .check_rows(rule = rule, output_id = id, part = "ard", item = "not checked", level = "note", message = msg)
      .check_run$fields[[.check_field_key(row)]] <- list(template = tpl, args = args, sheet = "analyses", row = "", field = "where")
      row
    }
    r <- list()
    if (nrow(cond)) r[[length(r) + 1L]] <- one(.nc_template_cond, c(checks, conds, why))
    for (i in seq_len(nrow(own))) r[[length(r) + 1L]] <- one(.nc_template_own, c(ownwhat[i], own$why[i]), rule = "K44")
    do.call(rbind, r)
  })
  do.call(rbind, out)
}
