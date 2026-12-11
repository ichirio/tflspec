# ============================================================================
#  Part SPEC files: one reader, one writer, one checker (tflspec#1051 T1)
# ----------------------------------------------------------------------------
#  A part SPEC is one YAML file of a company's standard: its `spec_version`
#  (one count with study.yml's, canon 12-01) and its rows as records, a
#  row's keys the columns of the workbook sheet it mirrors (R4).  The parts
#  so far: the ARD methods and statistics (2a, R/ard_parts.R), the code
#  templates and the setup code (2b, R/code_parts.R).  (The names are not
#  .spec_parts / .spec_part: those are a table's plan_append() parts,
#  R/spec_parts.R and R/spec_code.R.)  There is no catalog
#  of them: a function is given the file it needs (canon 12-04), a path or
#  the data frame (.spec_part_file()).  A file given is the whole part: it is
#  never merged row by row with the built-in.  The format, the read and the
#  check are tflspec's; the copy into a study is tflplanner's (canon 1.43).
# ============================================================================

# What each part is:
#   file      the recommended file name (12-04: only recommended)
#   rows      the file's key holding the rows
#   what      the part as a message names it ("ARD methods")
#   key       the column a row is known by in a message (NULL: its number)
#   unique    the columns that are one row each (NULL: none)
#   required  the columns a row must give, not blank
#   present   the keys every record has, blank or not (setup_code's `code`:
#             a blank line of the program is written `code: ""`)
#   blank     how a blank cell reads, as the built-in has it: one value, or
#             a value by column
#   check     the part's own checks, function(d, where)
#   builtin   the built-in frame; read / write, the exports' names
.spec_part_files <- list(
  methods = list(
    file = "ard_methods.yml", rows = "methods", what = "ARD methods", key = "method",
    unique = "method", required = c("method", "call", "kind"), present = character(),
    blank = "", check = function(d, where) .ard_part_check(d, "methods", where),
    builtin = function() .ard_methods_builtin(),
    read = "tfl_read_ard_methods", write = "tfl_write_ard_methods"),
  statistics = list(
    file = "ard_statistics.yml", rows = "statistics", what = "ARD statistics",
    key = "statistic", unique = c("statistic", "kind"), required = c("statistic", "kind"),
    present = character(), blank = NA_character_,
    check = function(d, where) .ard_part_check(d, "statistics", where),
    builtin = function() .ard_statistics_builtin(),
    read = "tfl_read_ard_statistics", write = "tfl_write_ard_statistics"),
  code_templates = list(
    file = "code_templates.yml", rows = "code_templates", what = "code templates", key = "name",
    unique = "name", required = "name", present = character(), blank = NA_character_,
    check = function(d, where) .code_templates_check(d, where),
    builtin = function() tfl_builtin_standards()$code_templates,
    read = "tfl_read_code_templates", write = "tfl_write_code_templates"),
  setup_code = list(
    file = "setup_code.yml", rows = "setup_code", what = "setup code", key = NULL,
    unique = NULL, required = character(), present = "code",
    blank = c(code = "", note = NA_character_),
    check = function(d, where) .setup_code_check(d, where),
    builtin = function() tfl_builtin_standards()$setup_code,
    read = "tfl_read_setup_code", write = "tfl_write_setup_code"))

# the part's columns, in order: the built-in's
.spec_part_cols <- function(part) names(.spec_part_files[[part]]$builtin())

# how a blank cell of column `col` reads
.spec_part_blank <- function(p, col) {
  b <- p$blank
  if (length(b) == 1L && is.null(names(b))) b else unname(b[[col]])
}

# a row as a message names it: "row 3" or "row 3, `name` setup"
.spec_part_row <- function(p, d, i) {
  if (is.null(p$key)) sprintf("row %d", i) else sprintf("row %d, `%s` %s", i, p$key, d[[p$key]][[i]])
}

# A part given where it is taken: NULL (not given), a data frame (taken as
# it is), or the path of its file (read and checked)
.spec_part_file <- function(x, part) {
  if (is.null(x) || is.data.frame(x)) return(x)
  if (is.character(x) && length(x) == 1L && !is.na(x)) return(.spec_part_read(x, part))
  p <- .spec_part_files[[part]]
  .ard_stop(sprintf("`%s`: the %s, a data frame or the path of its file (%s); got %s.",
                    part, p$what, p$file, .what(x)))
}

# ---- read ----------------------------------------------------------------------

.spec_part_read <- function(file, part) {
  p <- .spec_part_files[[part]]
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
  .spec_part_version(y[["spec_version"]], where)
  bad <- setdiff(names(y), c("spec_version", p$rows))
  if (length(bad)) {
    .ard_stop(sprintf("%s: a key it does not take: %s; it takes `spec_version`, `%s`.",
                      where, paste0("`", bad, "`", collapse = ", "), p$rows))
  }
  rows <- y[[p$rows]]
  if (is.null(rows)) rows <- list()
  if (!is.list(rows) || (length(rows) && !is.null(names(rows)))) {
    .ard_stop(sprintf("%s: `%s:` is the rows, a sequence of records (`- %s: ...`).",
                      where, p$rows, p$key %||% p$present[1L]))
  }
  d <- .spec_part_frame(rows, part, where)
  .spec_part_check(d, part, where)
  d
}

# the file's spec_version: none or an older one stops with what to write
# (one count with study.yml's, .spec_version), a newer one asks for a newer
# tflspec
.spec_part_version <- function(v, where) {
  chk <- .spec_version_check(v)
  n <- chk$n
  if (chk$state == "bad") {
    .ard_stop(sprintf("%s has a spec_version that is not a number.", where))
  }
  if (chk$state == "old") {
    .ard_stop(sprintf("%s: %s: write `spec_version: %d` at its top (the SPEC's form this tflspec reads).",
                      where, if (is.null(v)) "no `spec_version`" else sprintf("spec_version %d", n),
                      .spec_version))
  }
  if (chk$state == "new") {
    .ard_stop(sprintf("%s is of spec_version %d; this tflspec reads up to %d. Update tflspec.",
                      where, n, .spec_version))
  }
  invisible()
}

# the records as the part's data frame: every column, in the built-in's
# order, a blank cell the part's blank
.spec_part_frame <- function(rows, part, where) {
  p <- .spec_part_files[[part]]
  cols <- .spec_part_cols(part)
  out <- lapply(seq_along(rows), function(i) {
    r <- rows[[i]]
    at <- sprintf("%s: `%s:` row %d", where, p$rows, i)
    if (!is.list(r) || is.null(names(r)) || !length(r)) {
      .ard_stop(sprintf("%s is not a record (`%s: ...`, a key a column).", at,
                        p$key %||% p$present[1L]))
    }
    bad <- setdiff(names(r), cols)
    if (length(bad)) {
      near <- vapply(bad, .near_name, "", known = cols)
      hint <- ifelse(is.na(near), "", sprintf(" (did you mean `%s`?)", near))
      .ard_stop(sprintf("%s: a key it does not take: %s; a row takes %s.", at,
                        paste0("`", bad, "`", hint, collapse = ", "),
                        paste0("`", cols, "`", collapse = ", ")))
    }
    miss <- setdiff(p$present, names(r))
    if (length(miss)) {
      .ard_stop(sprintf("%s gives no `%s` (a blank one is `%s: \"\"`).", at, miss[1L], miss[1L]))
    }
    vals <- lapply(cols, function(k) {
      v <- r[[k]]
      if (is.null(v)) return(.spec_part_blank(p, k))
      if (is.list(v) || length(v) != 1L) {
        .ard_stop(sprintf("%s: `%s` is one value, not %s.", at, k, .what(v)))
      }
      v <- if (is.na(v)) NA_character_ else as.character(v)
      if (is.na(v) || !nzchar(trimws(v))) .spec_part_blank(p, k) else v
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
# each key once, then the part's own (its check())
.spec_part_check <- function(d, part, where) {
  p <- .spec_part_files[[part]]
  blank <- function(v) is.na(v) | !nzchar(trimws(v))
  for (k in p$required) {
    i <- which(blank(d[[k]]))
    if (length(i)) {
      .ard_stop(sprintf("%s: row(s) %s give no `%s` (a row must give %s).", where,
                        paste(i, collapse = ", "), k,
                        paste0("`", p$required, "`", collapse = ", ")))
    }
  }
  if (length(p$unique)) {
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
  }
  p$check(d, where)
  invisible(d)
}

# ---- write ---------------------------------------------------------------------

.spec_part_write <- function(x, file, part) {
  p <- .spec_part_files[[part]]
  fn <- paste0(p$write, "()")
  if (!is.data.frame(x)) {
    .ard_stop(sprintf("%s: `x` is the %s, a data frame; got %s.", fn, p$what, .what(x)))
  }
  if (!is.character(file) || length(file) != 1L || is.na(file)) {
    .ard_stop(sprintf("%s: `file` must be a path; got %s.", fn, .what(file)))
  }
  cols <- .spec_part_cols(part)
  bad <- setdiff(names(x), cols)
  if (length(bad)) {
    .ard_stop(sprintf("%s: `x` has columns the part does not take: %s; it takes %s.", fn,
                      paste0("`", bad, "`", collapse = ", "), paste0("`", cols, "`", collapse = ", ")))
  }
  d <- as.data.frame(lapply(stats::setNames(cols, cols), function(k) {
    v <- if (k %in% names(x)) as.character(x[[k]]) else rep(NA_character_, nrow(x))
    v[is.na(v) | !nzchar(trimws(v))] <- .spec_part_blank(p, k)
    v
  }), stringsAsFactors = FALSE)
  .spec_part_check(d, part, fn)
  # (a blank cell is left out of its record; a key every record has is
  # written blank, `code: ""`)
  rows <- lapply(seq_len(nrow(d)), function(i) {
    r <- as.list(d[i, , drop = FALSE])
    keep <- names(r) %in% p$present | !vapply(r, function(v) is.na(v) || !nzchar(trimws(v)), NA)
    r <- r[keep]
    for (k in intersect(p$present, names(r))) if (is.na(r[[k]])) r[[k]] <- ""
    r
  })
  y <- stats::setNames(list(.spec_version, rows), c("spec_version", p$rows))
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  .yaml_write(y, file, indent.mapping.sequence = TRUE)
  invisible(file)
}

# ---- the study's copied standard (tfl_check_spec(), spec 9-1-1-7) --------------

# The `standards =` keys that are part SPEC files, and their parts
.standards_parts <- c(ard_methods = "methods", ard_statistics = "statistics",
                      code_templates = "code_templates")

# The study's copied standard (canon 12-09): the part files of its series'
# copy (spec/series/<series>/<file>, the first copy by name, as tflplanner
# reads it), by path, as `standards =` takes them; list() when it has none
# (tflspec's own).  `dir`, the study folder.
.study_standards <- function(dir) {
  if (is.null(dir)) return(list())
  root <- .study_series_root(dir)
  s <- .study_series_copies(dirname(root))
  if (!length(s)) return(list())
  f <- file.path(root, s[1L], vapply(.spec_part_files[.standards_parts], `[[`, "", "file"))
  names(f) <- names(.standards_parts)
  as.list(f[file.exists(f)])
}

# `standards` (as tfl_ard_program() takes it) for tfl_check_spec(): each
# part file read and checked against its keys (.spec_part_file()); one that
# does not read is an `error` row (part "file", its file's name) and the
# part is tflspec's own.  The options.yml of the study's series copies
# (`dir`, the study folder) against options.yml's keys too.  Gives
# list(standards, rows).
.check_standards_read <- function(standards, dir = NULL) {
  rows <- list(.check_rows())
  for (k in intersect(names(standards), names(.standards_parts))) {
    x <- standards[[k]]
    v <- tryCatch(.spec_part_file(x, .standards_parts[[k]]), error = function(e) e)
    if (inherits(v, "error")) {
      item <- if (is.character(x) && length(x) == 1L) basename(x) else k
      rows[[length(rows) + 1L]] <- .check_rows(output_id = NA_character_, part = "file", item = item,
                                               level = "error", message = .ai_one_line(conditionMessage(v)))
      standards[[k]] <- NULL
    } else {
      standards[[k]] <- v
    }
  }
  if (!is.null(dir)) {
    root <- .study_series_root(dir)
    for (s in .study_series_copies(dirname(root))) {
      f <- file.path(root, s, .study_file("options"))
      if (!file.exists(f)) next
      y <- tryCatch(.yaml_read(f, handlers = .yaml_handlers()), error = function(e) e)
      rows[[length(rows) + 1L]] <- if (inherits(y, "error")) {
        .check_rows(output_id = NA_character_, part = "file", item = basename(f), level = "error",
                    message = paste("the YAML cannot be read:", .ai_one_line(conditionMessage(y))))
      } else {
        .spec_keys_check_rows(.options_yml_key_problems(y, file.path(s, basename(f))))
      }
    }
  }
  list(standards = standards, rows = do.call(rbind, rows))
}
