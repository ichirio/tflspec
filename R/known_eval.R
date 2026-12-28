# A condition read in the check, counted only when it is made of known functions.
#
# The checks that count rows (what a `where` keeps, a derived value, a list of
# constants) run the condition on the data, to say a number.  They run it only
# when every function in it is on this list, in an environment that holds the
# list's functions and nothing else (its parent is the empty environment, so
# the global environment, the session's own functions and the packages'
# are not reached).  A condition with another function -- a study's own, a
# company's -- is "not counted": the check says nothing of it and goes on, no
# error and no refusal.  The condition is the person's own; this is about what
# a check runs, not what a SPEC may say.

.known_fns <- c(
  "(", "&", "|", "!", "&&", "||", "==", "!=", "<", "<=", ">", ">=", "+", "-", "*", "/", "^",
  "%%", "%/%", "%in%", ":", "~", "[", "[[", "if", "c", "list", "is.na", "is.finite", "isTRUE", "isFALSE",
  "nchar", "toupper", "tolower", "trimws", "substr", "substring", "startsWith", "endsWith",
  "grepl", "sub", "gsub", "paste", "paste0", "as.numeric", "as.integer", "as.character",
  "as.logical", "abs", "round", "floor", "ceiling", "sqrt", "exp", "log", "sum", "mean",
  "median", "sd", "var", "quantile", "min", "max", "length", "rev", "sort", "unique", "seq_len", "seq_along", "rep",
  "ifelse", "any", "all", "which", "nlevels", "levels", "factor", "is.numeric", "is.character",
  "xor", "any", "range", "pmin", "pmax", "setdiff", "union", "intersect", "match", "rank", "order",
  "cumsum", "diff", "table", "names", "seq", "numeric", "character", "logical",
  "as.Date", "sprintf", "format", "is.null", "nzchar", "duplicated", "{", "$")
# values a condition may name besides the data's columns
.known_values <- list(T = TRUE, F = FALSE, pi = pi, LETTERS = LETTERS, letters = letters)
.known_pkg_fns <- list(
  base = .known_fns,
  stats = c("median", "sd", "var", "quantile"),
  dplyr = c("between", "coalesce", "if_else", "case_when", "na_if", "recode", "n_distinct", "lag", "lead", "row_number"),
  stringr = c("str_detect", "str_starts", "str_ends", "str_to_upper", "str_to_lower", "str_trim", "str_sub", "str_length"))

# every call in `e` is of a known function (a name of the list, or `pkg::name` of a known package)
.known_ok <- function(e) {
  if (is.call(e)) {
    h <- e[[1L]]
    ok <- if (is.name(h)) {
      as.character(h) %in% .known_fns
    } else if (is.call(h) && identical(h[[1L]], as.name("::")) && length(h) == 3L &&
               is.name(h[[2L]]) && is.name(h[[3L]])) {
      as.character(h[[3L]]) %in% .known_pkg_fns[[as.character(h[[2L]])]]
    } else FALSE
    return(ok && all(vapply(as.list(e)[-1L], function(a) missing(a) || identical(a, quote(expr = )) || .known_ok(a), NA)))
  }
  if (is.expression(e)) return(all(vapply(as.list(e), .known_ok, NA)))
  is.atomic(e) || is.name(e) || is.null(e)
}

.known_memo <- new.env(parent = emptyenv())

.known_plain_data <- function(data) {
  if (!is.data.frame(data) && !is.list(data)) return(data)
  out <- lapply(data, function(x) {
    if (is.object(x) && !inherits(x, c("Date", "factor"))) {
      x <- tryCatch(as.vector(unclass(x)), error = function(e) NA)
    }
    x
  })
  tryCatch(as.data.frame(out, stringsAsFactors = FALSE, check.names = FALSE, optional = TRUE),
           error = function(e) out)
}

# the environment the condition runs in: the known functions, parent empty
.known_env <- function() {
  env <- .known_memo$env
  if (is.null(env)) {
    env <- new.env(parent = emptyenv())
    for (f in unique(.known_fns)) {
      fn <- if (exists(f, envir = baseenv(), inherits = FALSE)) get(f, envir = baseenv()) else getExportedValue("stats", f)
      assign(f, fn, envir = env)
    }
    assign("::", get("::", envir = baseenv()), envir = env)
    for (v in names(.known_values)) assign(v, .known_values[[v]], envir = env)
    .known_memo$env <- env
  }
  env
}

# The value of the condition `e` (a call, a name or a constant, as parse() gives it) on `data` (a data frame; none for a
# constant), or NULL when it is not counted: a function that is not on the list, or an error
.known_eval <- function(e, data = NULL) {
  if (!.known_ok(e)) {
    .not_checked_add(.known_unknown_fns(e))
    return(NULL)
  }
  env <- .known_env()
  # (the columns as their base type, a Date or a factor as it is: a method of the
  # global environment for another class is not reached through sort(), %in% ...)
  if (!is.null(data)) data <- .known_plain_data(data)
  tryCatch(if (is.null(data)) eval(e, env) else eval(e, data, env), error = function(err) NULL)
}

# The functions of `e` that are not on the list
.known_unknown_fns <- function(e) {
  if (is.expression(e)) return(unique(unlist(lapply(as.list(e), .known_unknown_fns))))
  if (!is.call(e)) return(character())
  h <- e[[1L]]
  own <- if (is.name(h)) {
    if (as.character(h) %in% .known_fns) character() else as.character(h)
  } else if (is.call(h) && identical(h[[1L]], as.name("::")) && length(h) == 3L &&
             is.name(h[[2L]]) && is.name(h[[3L]])) {
    if (as.character(h[[3L]]) %in% .known_pkg_fns[[as.character(h[[2L]])]]) character()
    else paste0(as.character(h[[2L]]), "::", as.character(h[[3L]]))
  } else "(a computed function)"
  unique(c(own, unlist(lapply(as.list(e)[-1L], function(a) {
    if (missing(a)) character() else .known_unknown_fns(a)
  }))))
}

# What a check could not look at: the functions a condition or a method names
# that are not known here, said once for each report as a note,
# "arguments of <name> not checked: the function isn't known here".  The
# check opens it (.not_checked_open()), a report at a time.
.not_checked <- new.env(parent = emptyenv())
.not_checked_open <- function() {
  .not_checked$on <- TRUE
  .not_checked$seen <- character()
}
.not_checked_close <- function() .not_checked$on <- FALSE
.not_checked_add <- function(fns) {
  if (isTRUE(.not_checked$on) && length(fns)) {
    .not_checked$seen <- unique(c(.not_checked$seen, fns))
  }
  invisible()
}
# the names seen since the last call, as the notes' texts
.not_checked_take <- function() {
  s <- .not_checked$seen
  .not_checked$seen <- character()
  if (!length(s)) return(character())
  sprintf("arguments of %s not checked: the function isn't known here", s)
}
