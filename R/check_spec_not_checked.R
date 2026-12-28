# What a check could not work out is said once (R/check_spec.R): one row a
# report, level "note", listing the checks that did not run and why -- a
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
  columns = "datasets and columns",
  no_codelist = "variables with no code list",
  where_values = "values of a condition")

.nc_add <- function(kind, id, what = "", why = "") {
  if (is.null(.nc$items)) return(invisible(NULL))
  .nc$items[[length(.nc$items) + 1L]] <- list(
    kind = kind, output_id = as.character(id %||% NA_character_)[1L],
    check = .nc$check %||% NA_character_, what = what, why = why)
  invisible(NULL)
}

# Runs one data check; what it breaks on is the check's own error, said in
# the row (not taken for a fault of the report), and the check gives no rows
.nc_check <- function(name, expr) {
  was <- .nc$check
  .nc$check <- name
  on.exit(.nc$check <- was, add = TRUE)
  tryCatch(expr, error = function(e) {
    .nc_add("own", NA_character_, why = gsub("\\s+", " ", conditionMessage(e)))
    .check_rows()
  })
}

# The functions of dplyr, the way a report's program has them attached
.nc_env <- local({
  env <- NULL
  function() {
    if (is.null(env)) {
      env <- new.env(parent = baseenv())
      ns <- asNamespace("dplyr")
      for (n in getNamespaceExports("dplyr")) {
        v <- get0(n, ns, inherits = FALSE)
        if (is.function(v)) assign(n, v, envir = env)
      }
      env <<- env
    }
    env
  }
})

# one row a report with something not checked
.nc_rows <- function() {
  it <- .nc$items
  if (!length(it)) return(.check_rows())
  d <- do.call(rbind, lapply(it, function(x) data.frame(
    kind = x$kind, output_id = x$output_id, check = x$check, what = x$what, why = x$why,
    stringsAsFactors = FALSE)))
  ids <- unique(d$output_id)
  out <- lapply(ids, function(id) {
    s <- d[is.na(d$output_id) & is.na(id) | (!is.na(d$output_id) & d$output_id %in% id), , drop = FALSE]
    s <- s[!duplicated(s[c("kind", "check", "what", "why")]), , drop = FALSE]
    cond <- s[s$kind == "condition", , drop = FALSE]
    own <- s[s$kind == "own", , drop = FALSE]
    nm <- unique(stats::na.omit(unname(.nc_names[cond$check])))
    # (a check whose own code broke is named with the rest)
    nm <- unique(c(nm, stats::na.omit(unname(.nc_names[own$check]))))
    parts <- character()
    if (nrow(cond)) {
      one <- unique(paste0(ifelse(nzchar(cond$what), paste0(cond$what, " "), ""), cond$why))
      parts <- c(parts, paste0(
        "Not checked: ", if (length(nm)) paste(nm, collapse = ", ") else "some checks", ". ",
        "A condition could not be run by the check: ", paste(one, collapse = "; "),
        ". Preview the report to see whether it holds."))
    }
    if (nrow(own)) {
      parts <- c(parts, paste0(
        "An error in the check (not a fault of the report): ",
        paste(unique(own$why), collapse = "; "), "."))
    }
    .check_rows(output_id = id, part = "ard", item = "not checked", level = "note",
                message = paste(parts, collapse = " "))
  })
  do.call(rbind, out)
}
