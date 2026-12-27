# ============================================================================
#  The texts of a SPEC that a function turns into code (spec 5-11-18)
# ----------------------------------------------------------------------------
#  A text is not always only a text.  stat_summary(fun = "median") looks the
#  function up by its name, facet_wrap("AVISIT") parses it, and a glue text
#  runs what stands in its braces, `{...}` -- also a text that only ends up in
#  a message of the package.  tfl_spec_r_exprs() gives these as rows of the
#  kind `text`: the code as it would run, with its place.  It judges nothing.
#
#  inst/spec/text_code.csv is the list, one row a function (`fn`, `*` at its
#  end for a family) and argument (`arg`, `list$*` for the entries of a list
#  passed on), with its `kind`:
#
#    name   a function's name, looked up and called: "median" is median()
#    code   parsed as R and evaluated: a facet's "AVISIT", "~ AVISIT"
#    glue   what stands in the braces is evaluated
#
#  Braces are looked for in every text of a report, not only in the arguments
#  of kind `glue`: cards puts a column's name in its messages, which cli
#  evaluates.  The rows `glue` are the arguments whose text must be readable
#  beforehand: one put together when the program runs (paste0(...)) is a row
#  with an `error`, as it is for `name` and `code`.
#
#  test-spec-r-exprs-text.R runs a harmless trace through every row, and
#  through the arguments of the figure and ARD functions with no row.
# ============================================================================

.text_code_store <- new.env(parent = emptyenv())

.text_code_table <- function() {
  if (is.null(.text_code_store$rows)) {
    .text_code_store$rows <- .csv_read(system.file("spec", "text_code.csv", package = "tflspec", mustWork = TRUE),
                                       colClasses = "character", na.strings = "")
  }
  .text_code_store$rows
}

# The kinds of a function's arguments: a named vector, arg -> kind.  The
# function by its name alone (`pkg::` aside)
.text_code_args <- function(fn) {
  t <- .text_code_table()
  fam <- endsWith(t$fn, "*")
  hit <- t$fn == fn | (fam & startsWith(fn, sub("[*]$", "", t$fn)))
  # (a function's own row before its family's)
  t <- t[hit, , drop = FALSE][order(fam[hit]), , drop = FALSE]
  t <- t[!duplicated(t$arg), , drop = FALSE]
  stats::setNames(t$kind, t$arg)
}

# base's functions that make a text of others: what they give is not known
# before the program runs
.text_makers <- c("paste", "paste0", "sprintf", "format", "sub", "gsub", "substr", "substring", "tolower", "toupper",
                  "trimws", "as.character", "rev", "strrep", "chartr", "casefold", "formatC", "toString", "sQuote",
                  "dQuote", "encodeString", "glue", "str_glue", "str_c", "str_replace", "str_replace_all")

# The name of the function a call calls (`pkg::` aside), "" when it is none
.text_head <- function(e) {
  h <- if (is.call(e)) e[[1L]]
  if (is.name(h)) return(as.character(h))
  if (is.call(h) && is.name(h[[1L]]) && as.character(h[[1L]]) %in% c("::", ":::")) return(as.character(h[[3L]]))
  ""
}

# A function's name in a text as the call of it: "median" is median(),
# "stats::sd" stats::sd().  A text that is no name is not found by R either,
# but is shown as the code it holds.
.text_name_call <- function(s, package = NA_character_) {
  re <- "^(?:([A-Za-z][A-Za-z0-9.]*):::?)?([A-Za-z.][A-Za-z0-9._]*)$"
  m <- regmatches(s, regexec(re, trimws(s), perl = TRUE))[[1L]]
  if (!length(m)) return(.text_parse(s))
  pk <- if (nzchar(m[2L])) m[2L] else package
  f <- as.name(m[3L])
  list(expr = list(as.call(list(if (is.na(pk) || pk %in% "base") f else call("::", as.name(pk), f)))))
}

.text_parse <- function(s) {
  tryCatch(list(expr = as.list(parse(text = s, keep.source = FALSE))),
           error = function(e) list(error = .r_parse_message(conditionMessage(e), s)))
}

# The code in a text's braces: every `{...}` that reads as R and calls
# something.  Each opening brace with each closing one after it, as a brace in
# a quoted text (`{f("}")}`) does not end the code.
.text_braces <- function(s) {
  if (is.na(s) || !grepl("[{].*[(].*[}]", s)) return(list())
  ch <- strsplit(s, "", fixed = TRUE)[[1L]]
  out <- list()
  for (i in which(ch == "{")) {
    for (j in which(ch == "}")) {
      if (j < i + 3L) next
      e <- tryCatch(parse(text = paste(ch[(i + 1L):(j - 1L)], collapse = ""), keep.source = FALSE), error = function(e) NULL)
      if (length(e) && any(vapply(e, is.call, NA))) out <- c(out, as.list(e))
    }
  }
  unique(out)
}

# A text made when the program runs that may hold braces: a piece of it opens
# or closes one the piece alone does not, or is changed in its braces
.text_makes_braces <- function(e) {
  if (!.text_head(e) %in% .text_makers) return(FALSE)
  s <- unlist(lapply(as.list(e)[-1L], function(a) if (!missing(a) && is.character(a)) a))
  s <- s[!is.na(s) & grepl("[{}]", s)]
  if (!length(s)) return(FALSE)
  if (!.text_head(e) %in% c("paste", "paste0", "format", "as.character")) return(any(grepl("{", s, fixed = TRUE)))
  any(nchar(gsub("[^{]", "", s)) != nchar(gsub("[^}]", "", s)))
}

# The arguments of a call by name: those given by position as its function
# names them, where the package is installed
.text_call_args <- function(e) {
  a <- as.list(e)[-1L]
  nm <- names(a) %||% rep("", length(a))
  if (all(nzchar(nm))) return(a)
  h <- e[[1L]]
  pk <- if (is.call(h)) as.character(h[[2L]]) else c("ggplot2", "scales", "dplyr", "cards", "cardx", "ggsurvfit", "ggh4x")
  for (p in pk) {
    f <- tryCatch(getExportedValue(p, .text_head(e)), error = function(err) NULL)
    if (!is.function(f)) next
    m <- tryCatch(as.list(match.call(f, e, expand.dots = TRUE))[-1L], error = function(err) NULL)
    if (length(m) == length(a)) return(m)
  }
  a
}

# The rows of one expression: list(at, text, expr | error), `at` the
# arguments' names down to the text.  `made`: the names the report gives a
# value itself (its objects, an assignment): one in a function's place may
# hold a text.
.text_code_scan <- function(e, made = character()) {
  out <- list()
  add <- function(at, text, r) {
    out[[length(out) + 1L]] <<- c(list(at = at, text = text), r)
    invisible()
  }
  run_time <- function(at, e, what) {
    add(at, .fig_deparse(e), list(error = sprintf("%s: it is known only when the program runs", what)))
  }
  # a value in an argument of a kind
  slot <- function(v, kind, at, package) {
    if (missing(v) || is.null(v)) return(invisible())
    if (is.character(v)) {
      for (s in v[!is.na(v)]) {
        if (kind == "name") add(at, s, .text_name_call(s, package))
        if (kind == "code") {
          r <- .text_parse(s)
          # (its names are columns)
          if (length(r$expr)) r$expr <- lapply(r$expr, function(x) call("vars", x))
          add(at, s, r)
        }
      }
      return(invisible())
    }
    if (is.name(v)) {
      if (kind != "glue" && as.character(v) %in% made) run_time(at, v, "a value of the report's own in a function's place")
      return(invisible())
    }
    if (!is.call(v)) return(invisible())
    h <- .text_head(v)
    if (h %in% c("c", "list", "if", "ifelse", "(", "{", "alist")) {
      a <- as.list(v)[-1L]
      for (i in seq_along(a)) if (!(h %in% c("if", "ifelse") && i == 1L)) slot(a[[i]], kind, at, package)
    } else if (h %in% .text_makers || (kind == "name" && !.text_gives_fn(h))) {
      run_time(at, v, "a text made by a call")
    }
    invisible()
  }
  walk <- function(e, at) {
    if (missing(e)) return(invisible())
    if (is.character(e)) {
      for (s in e) for (b in .text_braces(s)) add(at, s, list(expr = list(b)))
      return(invisible())
    }
    if (is.pairlist(e)) {
      for (x in as.list(e)) walk(x, at)
      return(invisible())
    }
    if (!is.call(e)) return(invisible())
    if (.text_makes_braces(e)) run_time(at, e, "a text with braces made by a call")
    kinds <- .text_code_args(.text_head(e))
    a <- if (length(kinds)) .text_call_args(e) else as.list(e)[-1L]
    nm <- names(a) %||% rep("", length(a))
    package <- if (is.character(a[["package"]])) a[["package"]] else NA_character_
    for (i in seq_along(a)) {
      v <- a[[i]]
      if (missing(v)) next
      to <- c(at, if (nzchar(nm[i])) nm[i])
      k <- if (nm[i] %in% names(kinds)) kinds[[nm[i]]] else if ("*" %in% names(kinds)) kinds[["*"]]
      if (!is.null(k)) slot(v, k, to, package)
      # (a list passed on to another function: its entries)
      sub <- kinds[paste0(nm[i], "$*")]
      if (nzchar(nm[i]) && !is.na(sub)) slot(v, sub, to, package)
      walk(v, to)
    }
    if (is.call(e[[1L]])) walk(e[[1L]], at)
    invisible()
  }
  walk(e, character())
  out
}

# Functions whose value, in a function's place, is a function (or a value
# that is no text): written out, a formula, `pkg::name`, and ggplot2's and
# scales' makers of one
.text_gives_fn <- function(h) {
  h %in% c("function", "~", "::", ":::", "labeller", "as_labeller", "waiver", "Negate", "Vectorize") ||
    grepl("^(label|format|breaks|pal|transform)_|_(format|pal|trans)$", h)
}

# The names expressions give a value that is not a function written out
.text_made_names <- function(ex) {
  out <- character()
  walk <- function(e) {
    if (missing(e) || !is.call(e)) return(invisible())
    h <- .text_head(e)
    if (h %in% c("<-", "=", "<<-", "assign") && length(e) >= 3L && (is.name(e[[2L]]) || is.character(e[[2L]])) &&
        !identical(.text_head(e[[3L]]), "function")) out <<- c(out, as.character(e[[2L]]))
    if (h == "function") out <<- c(out, names(e[[2L]]))
    for (x in as.list(e)) walk(x)
  }
  for (e in ex) walk(e)
  unique(out)
}

# The rows of an analysis row's `args` (`name = value` pieces, as parsed): as
# the call of its method
.text_method_call <- function(method, args) {
  f <- if (is.character(method) && length(method) == 1L && !is.na(method)) sub("^.*:::?", "", method) else "ard_"
  if (!startsWith(f, "ard_")) f <- paste0("ard_", f)
  as.call(c(list(as.name(f)), args))
}
