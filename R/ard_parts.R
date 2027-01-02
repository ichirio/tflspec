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
#  a path or the data frame (.spec_part_file(), R/part_files.R).  A file given is the whole part:
#  it is never merged row by row with another.  The format, the read
#  and the check are tflspec's; the copy into a study is tflplanner's
#  (canon 1.43).
# ============================================================================

#' Read and write the ARD methods and statistics part files
#'
#' The ARD methods ([tfl_ard_methods()]) and the ARD statistics
#' ([tfl_ard_statistics()]) are part SPECs: one YAML file each,
#' `ard_methods.yml` and `ard_statistics.yml`.  A file holds the SPEC's
#' `spec_version` and the rows as records, a row's keys the columns of the
#' data frame (a blank cell is left out):
#'
#' ```yaml
#' spec_version: 3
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
#' file: its `spec_version` (a missing or older one is an error that says
#' what to write; a newer one asks you to update tflspec),
#' the keys a row takes (a closed list), the ones it must give (a method's
#' `method`, `call` and `kind`; a statistic's `statistic` and `kind`), each
#' `method` once (a `statistic` once a `kind`), each `kind` one of the
#' part's (a method's: `continuous`, `categorical`, `missing`, `none`; a
#' statistic's: `continuous`, `categorical`, `missing`, `result`), and each
#' `fun` the text of one function: a `function(...)` or a
#' function's name (`stats::var`), read and never run.
#'
#' A file is given where a catalog is taken -- `statistics =` and
#' `methods =` of [tfl_ard_spec()], [tfl_ard_code()], [tfl_build_ard()], and
#' `standards$ard_statistics` / `standards$ard_methods` of the program
#' makers ([tfl_ard_program()], [tfl_setup_program()]) -- as its path, in
#' place of the data frame.  The file is the whole part: a one-row methods
#' file gives one method, never merged with another.
#'
#' The core series `tflspec_v1` has both files beside its `series.yml` (the
#' standard methods and statistics belong to a series):
#' `file.path(tfl_series_dir("tflspec_v1"), "ard_methods.yml")`.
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
#'   file.path(tfl_series_dir("tflspec_v1"), "ard_statistics.yml"))
#' head(s[, c("statistic", "kind", "fmt")])
#' @export
tfl_read_ard_methods <- function(file) .spec_part_read(file, "methods")

#' @rdname tfl_read_ard_methods
#' @export
tfl_read_ard_statistics <- function(file) .spec_part_read(file, "statistics")

#' @rdname tfl_read_ard_methods
#' @param x The rows: a data frame of the part's columns (as
#'   [tfl_ard_methods()] / [tfl_ard_statistics()] give them).
#' @export
tfl_write_ard_methods <- function(x, file) .spec_part_write(x, file, "methods")

#' @rdname tfl_read_ard_methods
#' @export
tfl_write_ard_statistics <- function(x, file) .spec_part_write(x, file, "statistics")

# ---- check -------------------------------------------------------------------

# The ARD parts' own checks (R/part_files.R's checker runs them after the
# required columns and the keys): each `kind` the part's, each `fun` the
# text of a function
.ard_kinds <- list(methods = c("continuous", "categorical", "missing", "none"),
                   statistics = c("continuous", "categorical", "missing", "result"))

.ard_part_check <- function(d, part, where) {
  p <- .spec_part_files[[part]]
  kinds <- .ard_kinds[[part]]
  blank <- function(v) is.na(v) | !nzchar(trimws(v))
  i <- which(!d$kind %in% kinds)
  if (length(i)) {
    i <- i[1L]
    .ard_stop(sprintf("%s: row %d, `%s` %s: `kind` %s is not a kind of the ARD %s: %s.", where, i,
                      p$key, d[[p$key]][[i]], d$kind[[i]], part, paste(kinds, collapse = ", ")))
  }
  if ("makes" %in% names(d)) {
    for (i in which(!blank(d$makes))) {
      if (is.null(.makes_parse(d$makes[[i]]))) {
        .ard_stop(sprintf(paste0("%s: row %d, `%s` %s: `makes` %s is not of the form ",
                                 "`argument=variable | argument=variable` (e.g. `probs=prob | times=time`)."),
                          where, i, p$key, d[[p$key]][[i]], d$makes[[i]]))
      }
    }
  }
  if ("min_n" %in% names(d)) {
    for (i in which(!blank(d$min_n))) {
      n <- suppressWarnings(as.numeric(d$min_n[[i]]))
      if (is.na(n) || n < 1 || n != round(n)) {
        .ard_stop(sprintf("%s: row %d, `%s` %s: `min_n` %s is not a whole number of values (1 or more).",
                          where, i, p$key, d[[p$key]][[i]], d$min_n[[i]]))
      }
    }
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

# A method's `makes` column (SR1511) as a named character vector, argument =
# variable the call makes by itself (`probs=prob | times=time`); empty when
# blank, NULL when it is not of that form
.makes_parse <- function(x) {
  if (is.null(x) || is.na(x) || !nzchar(trimws(x))) return(character())
  parts <- trimws(strsplit(x, "|", fixed = TRUE)[[1L]])
  kv <- strsplit(parts, "=", fixed = TRUE)
  ok <- length(parts) > 0L && all(nzchar(parts)) &&
    all(vapply(kv, function(z) length(z) == 2L && all(grepl("^[A-Za-z_.][A-Za-z0-9_.]*$", trimws(z))), NA))
  if (!ok) return(NULL)
  stats::setNames(trimws(vapply(kv, `[`, "", 2L)), trimws(vapply(kv, `[`, "", 1L)))
}
