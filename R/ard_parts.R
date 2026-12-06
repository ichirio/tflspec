# ============================================================================
#  The ARD parts as part SPEC files (tflspec#1051 T1 step 2a)
# ----------------------------------------------------------------------------
#  The ARD methods and the ARD statistics are part SPECs (canon 12-05): one
#  YAML file each, `ard_methods.yml` / `ard_statistics.yml`, its rows as
#  records with the columns of tfl_ard_methods() / tfl_ard_statistics() (the
#  company workbook's sheets' columns) and the SPEC's `spec_version` (one
#  count with study.yml's, canon 12-01).  There is no catalog of them: a
#  function is given the file it needs (canon 12-04), as `methods =` /
#  `statistics =` or `standards$ard_methods` / `standards$ard_statistics`,
#  a path or the data frame (.ard_part()).  A file given is the whole part:
#  it is never merged row by row with the built-in.  The format, the read
#  and the check are tflspec's; the copy into a study is tflplanner's
#  (canon 1.43).
# ============================================================================

# What each part is: the file's key holding the rows, the key column (with
# the columns a row is known by), the columns a row must give, the values
# `kind` takes, and how a blank cell reads (as the built-in has it: the
# methods "", the statistics NA)
.ard_parts <- list(
  methods = list(
    file = "ard_methods.yml", rows = "methods", key = "method", unique = "method",
    required = c("method", "call", "kind"),
    kinds = c("continuous", "categorical", "missing", "none"),
    blank = "", builtin = function() .ard_methods_builtin(),
    read = "tfl_read_ard_methods", write = "tfl_write_ard_methods"),
  statistics = list(
    file = "ard_statistics.yml", rows = "statistics", key = "statistic",
    unique = c("statistic", "kind"), required = c("statistic", "kind"),
    kinds = c("continuous", "categorical", "missing", "result"),
    blank = NA_character_, builtin = function() .ard_statistics_builtin(),
    read = "tfl_read_ard_statistics", write = "tfl_write_ard_statistics"))

# the part's columns, in order: the built-in's
.ard_part_cols <- function(part) names(.ard_parts[[part]]$builtin())

#' Read and write the ARD methods and statistics part files
#'
#' The ARD methods ([tfl_ard_methods()]) and the ARD statistics
#' ([tfl_ard_statistics()]) are part SPECs: one YAML file each,
#' `ard_methods.yml` and `ard_statistics.yml`.  A file holds the SPEC's
#' `spec_version` and the rows as records, a row's keys the columns of the
#' data frame (a blank cell is left out):
#'
#' ```yaml
#' spec_version: 2
#' methods:
#'   - method: continuous
#'     label: Summary statistics
#'     call: cards::ard_summary
#'     kind: continuous
#'     note: summary statistics of numeric variables
#' ```
#'
#' (`statistics:` for `ard_statistics.yml`.)  The reader gives the data
#' frame [tfl_ard_methods()] / [tfl_ard_statistics()] give, and checks the
#' file: its `spec_version` (none stops: write the one this tflspec reads),
#' the keys a row takes (a closed list), the ones it must give (a method's
#' `method`, `call` and `kind`; a statistic's `statistic` and `kind`), each
#' `method` once (a `statistic` once a `kind`), each `kind` one of the
#' part's, and each `fun` the text of one function: a `function(...)` or a
#' function's name (`stats::var`), read and never run.
#'
#' A file is given where a catalog is taken -- `statistics =` and
#' `methods =` of [tfl_ard_spec()], [tfl_read_ard_spec()],
#' [tfl_write_ard_spec()], [tfl_ard_code()], [tfl_build_ard()], and
#' `standards$ard_statistics` / `standards$ard_methods` of the program
#' makers ([tfl_ard_program()], [tfl_setup_program()]) -- as its path, in
#' place of the data frame.  The file is the whole part: a one-row methods
#' file gives one method, never merged with the built-in.
#'
#' The package's sample standard has both, written from the built-in:
#' `system.file("extdata", "standard", "ard_methods.yml", package = "tflspec")`.
#'
#' @param file The part file (`ard_methods.yml`, `ard_statistics.yml`).
#' @return `tfl_read_ard_methods()`, `tfl_read_ard_statistics()`: a data
#'   frame, the columns of [tfl_ard_methods()] / [tfl_ard_statistics()].
#'   The writers: `file`, invisibly.
#' @examples
#' f <- tempfile(fileext = ".yml")
#' m <- tfl_ard_methods()
#' tfl_write_ard_methods(m[m$method %in% c("continuous", "categorical"), ], f)
#' tfl_read_ard_methods(f)[, c("method", "call", "kind")]
#'
#' s <- tfl_read_ard_statistics(
#'   system.file("extdata", "standard", "ard_statistics.yml", package = "tflspec"))
#' head(s[, c("statistic", "kind", "fmt")])
#' @export
tfl_read_ard_methods <- function(file) .ard_part_read(file, "methods")

#' @rdname tfl_read_ard_methods
#' @export
tfl_read_ard_statistics <- function(file) .ard_part_read(file, "statistics")

#' @rdname tfl_read_ard_methods
#' @param x The rows: a data frame of the part's columns (as
#'   [tfl_ard_methods()] / [tfl_ard_statistics()] give them).
#' @export
tfl_write_ard_methods <- function(x, file) .ard_part_write(x, file, "methods")

#' @rdname tfl_read_ard_methods
#' @export
tfl_write_ard_statistics <- function(x, file) .ard_part_write(x, file, "statistics")

# A part given where a catalog is taken: NULL (not given: the current one),
# a data frame (taken as it is), or the path of its file (read and checked)
.ard_part <- function(x, part) {
  if (is.null(x) || is.data.frame(x)) return(x)
  if (is.character(x) && length(x) == 1L && !is.na(x)) return(.ard_part_read(x, part))
  p <- .ard_parts[[part]]
  .ard_stop(sprintf("`%s`: the ARD %s, a data frame or the path of its file (%s); got %s.",
                    part, part, p$file, .what(x)))
}

# ---- read ----------------------------------------------------------------------

.ard_part_read <- function(file, part) {
  p <- .ard_parts[[part]]
  fn <- paste0(p$read, "()")
  if (!is.character(file) || length(file) != 1L || is.na(file)) {
    .ard_stop(sprintf("%s: `file` must be the path of %s; got %s.", fn, p$file, .what(file)))
  }
  if (!file.exists(file)) .stop_no_file(file, p$read)
  # (YAML 1.1's implicit booleans kept as text: a statistic is called N)
  y <- .yaml_read(file, handlers = .yaml_handlers()[c("bool#yes", "bool#no")])
  where <- sprintf("%s: %s", fn, file)
  if (!is.list(y) || is.null(names(y))) {
    .ard_stop(sprintf("%s is not a map of `spec_version` and `%s`.", where, p$rows))
  }
  .ard_part_version(y[["spec_version"]], where)
  bad <- setdiff(names(y), c("spec_version", p$rows))
  if (length(bad)) {
    .ard_stop(sprintf("%s: a key it does not take: %s; it takes `spec_version`, `%s`.",
                      where, paste0("`", bad, "`", collapse = ", "), p$rows))
  }
  rows <- y[[p$rows]]
  if (is.null(rows)) rows <- list()
  if (!is.list(rows) || (length(rows) && !is.null(names(rows)))) {
    .ard_stop(sprintf("%s: `%s:` is the rows, a sequence of records (`- %s: ...`).",
                      where, p$rows, p$key))
  }
  d <- .ard_part_frame(rows, part, where)
  .ard_part_check(d, part, where)
  d
}

# the file's spec_version: none or an older one stops with what to write
# (one count with study.yml's, .spec_version), a newer one asks for a newer
# tflspec
.ard_part_version <- function(v, where) {
  n <- if (is.null(v)) 0L else suppressWarnings(as.integer(v[1L]))
  if ((!is.null(v) && length(v) != 1L) || is.na(n)) {
    .ard_stop(sprintf("%s has a spec_version that is not a number.", where))
  }
  if (n < .spec_version) {
    .ard_stop(sprintf("%s: %s: write `spec_version: %d` at its top (the SPEC's form this tflspec reads).",
                      where, if (is.null(v)) "no `spec_version`" else sprintf("spec_version %d", n),
                      .spec_version))
  }
  if (n > .spec_version) {
    .ard_stop(sprintf("%s is of spec_version %d; this tflspec reads up to %d. Update tflspec.",
                      where, n, .spec_version))
  }
  invisible()
}

# the records as the part's data frame: every column, in the built-in's
# order, a blank cell the part's blank
.ard_part_frame <- function(rows, part, where) {
  p <- .ard_parts[[part]]
  cols <- .ard_part_cols(part)
  out <- lapply(seq_along(rows), function(i) {
    r <- rows[[i]]
    at <- sprintf("%s: `%s:` row %d", where, p$rows, i)
    if (!is.list(r) || is.null(names(r)) || !length(r)) {
      .ard_stop(sprintf("%s is not a record (`%s: ...`, a key a column).", at, p$key))
    }
    bad <- setdiff(names(r), cols)
    if (length(bad)) {
      near <- vapply(bad, .near_name, "", known = cols)
      hint <- ifelse(is.na(near), "", sprintf(" (did you mean `%s`?)", near))
      .ard_stop(sprintf("%s: a key it does not take: %s; a row takes %s.", at,
                        paste0("`", bad, "`", hint, collapse = ", "),
                        paste0("`", cols, "`", collapse = ", ")))
    }
    vals <- lapply(cols, function(k) {
      v <- r[[k]]
      if (is.null(v)) return(p$blank)
      if (is.list(v) || length(v) != 1L) {
        .ard_stop(sprintf("%s: `%s` is one value, not %s.", at, k, .what(v)))
      }
      v <- if (is.na(v)) NA_character_ else as.character(v)
      if (is.na(v) || !nzchar(trimws(v))) p$blank else v
    })
    stats::setNames(vals, cols)
  })
  if (!length(out)) {
    d <- as.data.frame(stats::setNames(replicate(length(cols), character(), simplify = FALSE), cols),
                       stringsAsFactors = FALSE)
    return(d)
  }
  d <- as.data.frame(do.call(rbind, lapply(out, function(v) as.data.frame(v, stringsAsFactors = FALSE))),
                     stringsAsFactors = FALSE)
  rownames(d) <- NULL
  d[cols]
}

# ---- check -------------------------------------------------------------------

# The rows' checks (the reader's and the writer's; one checker, tflplanner's
# read of the company workbook calls it too): the columns a row must give,
# each key once, each `kind` the part's, each `fun` the text of a function
.ard_part_check <- function(d, part, where) {
  p <- .ard_parts[[part]]
  blank <- function(v) is.na(v) | !nzchar(trimws(v))
  for (k in p$required) {
    i <- which(blank(d[[k]]))
    if (length(i)) {
      .ard_stop(sprintf("%s: row(s) %s give no `%s` (a row must give %s).", where,
                        paste(i, collapse = ", "), k,
                        paste0("`", p$required, "`", collapse = ", ")))
    }
  }
  dup <- duplicated(d[p$unique])
  if (any(dup)) {
    i <- which(dup)[1L]
    first <- d[i, p$unique, drop = FALSE]
    what <- if (length(p$unique) == 1L) {
      sprintf("%s %s appears twice", p$key, first[[1L]])
    } else {
      sprintf("%s %s appears twice for kind %s", p$key, first[[p$key]], first$kind)
    }
    .ard_stop(sprintf("%s: row %d: %s: each is one row.", where, i, what))
  }
  i <- which(!d$kind %in% p$kinds)
  if (length(i)) {
    i <- i[1L]
    .ard_stop(sprintf("%s: row %d, `%s` %s: `kind` %s is not a kind of the ARD %s: %s.", where, i,
                      p$key, d[[p$key]][[i]], d$kind[[i]], part, paste(p$kinds, collapse = ", ")))
  }
  if ("fun" %in% names(d)) {
    for (i in which(!blank(d$fun))) {
      msg <- .ard_fun_problem(d$fun[[i]])
      if (!is.null(msg)) {
        .ard_stop(sprintf("%s: row %d, `%s` %s: `fun` %s", where, i, p$key, d[[p$key]][[i]], msg))
      }
    }
  }
  invisible(d)
}

# Why `txt` is not the text of a function (NULL when it is): one expression,
# a `function(...)`, a base R function's name (`var`) or `pkg::name` (an
# exported function of an installed package).  Read, never run: the text is
# written into the ARD program as code (.fun_block()), so only what that
# code needs is checked; the packages the program attaches are not known
# here, so any other name is written `pkg::name`.
.ard_fun_problem <- function(txt) {
  e <- tryCatch(parse(text = txt, keep.source = FALSE), error = function(e) e)
  if (inherits(e, "error")) {
    return(sprintf("does not read as R: %s", conditionMessage(e)))
  }
  if (length(e) != 1L) return("is one function, not several expressions.")
  x <- e[[1L]]
  if (is.call(x) && identical(x[[1L]], as.name("function"))) return(NULL)
  if (is.call(x) && identical(x[[1L]], as.name(":::"))) {
    return(sprintf("names %s, a package's internal function: write an exported one, `pkg::name`.",
                   paste(deparse(x), collapse = "")))
  }
  if (is.call(x) && identical(x[[1L]], as.name("::"))) {
    pkg <- as.character(x[[2L]])
    nm <- as.character(x[[3L]])
    if (!requireNamespace(pkg, quietly = TRUE)) {
      return(sprintf("names %s::%s, and the package %s is not installed.", pkg, nm, pkg))
    }
    f <- tryCatch(getExportedValue(pkg, nm), error = function(e) NULL)
    if (is.function(f)) return(NULL)
    return(sprintf("names %s::%s, which is not an exported function of %s.", pkg, nm, pkg))
  }
  if (is.name(x)) {
    f <- get0(as.character(x), envir = baseenv(), mode = "function")
    if (is.function(f)) return(NULL)
    return(sprintf("names %s, not a base R function: write it as pkg::name.", as.character(x)))
  }
  "is not a function: write `function(x) ...` or a function's name (pkg::name)."
}

# ---- write ---------------------------------------------------------------------

.ard_part_write <- function(x, file, part) {
  p <- .ard_parts[[part]]
  fn <- paste0(p$write, "()")
  if (!is.data.frame(x)) {
    .ard_stop(sprintf("%s: `x` is the ARD %s, a data frame; got %s.", fn, part, .what(x)))
  }
  if (!is.character(file) || length(file) != 1L || is.na(file)) {
    .ard_stop(sprintf("%s: `file` must be a path; got %s.", fn, .what(file)))
  }
  cols <- .ard_part_cols(part)
  bad <- setdiff(names(x), cols)
  if (length(bad)) {
    .ard_stop(sprintf("%s: `x` has columns the part does not take: %s; it takes %s.", fn,
                      paste0("`", bad, "`", collapse = ", "), paste0("`", cols, "`", collapse = ", ")))
  }
  d <- as.data.frame(lapply(stats::setNames(cols, cols), function(k) {
    v <- if (k %in% names(x)) as.character(x[[k]]) else rep(NA_character_, nrow(x))
    v[!is.na(v) & !nzchar(trimws(v))] <- NA
    v
  }), stringsAsFactors = FALSE)
  .ard_part_check(d, part, fn)
  rows <- lapply(seq_len(nrow(d)), function(i) {
    r <- as.list(d[i, , drop = FALSE])
    r[!vapply(r, is.na, NA)]
  })
  y <- stats::setNames(list(.spec_version, rows), c("spec_version", p$rows))
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  .yaml_write(y, file, indent.mapping.sequence = TRUE)
  invisible(file)
}
