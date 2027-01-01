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
#  never merged row by row with another.  The format, the read and the
#  check are tflspec's; the copy into a study is tflplanner's (canon 1.43).
#  The standard files themselves are the series' (canon 12-12): tflspec_v1
#  holds them beside its series.yml, and tflspec has none of its own
#  (.series_part(), .study_part_file()).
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
#   blank     how a blank cell reads: one value, or a value by column
#   check     the part's own checks, function(d, where)
#   cols      the part's columns, in order
#   read / write, the exports' names
.spec_part_files <- list(
  methods = list(
    file = "ard_methods.yml", rows = "methods", what = "ARD methods", key = "method",
    unique = "method", required = c("method", "call", "kind"), present = character(),
    blank = "", check = function(d, where) .ard_part_check(d, "methods", where),
    cols = c("method", "label", "call", "kind", "defaults", "statistics", "formats", "note",
             "form", "blank_as_missing", "min_n", "makes"),
    read = "tfl_read_ard_methods", write = "tfl_write_ard_methods"),
  statistics = list(
    file = "ard_statistics.yml", rows = "statistics", what = "ARD statistics",
    key = "statistic", unique = c("statistic", "kind"), required = c("statistic", "kind"),
    present = character(), blank = NA_character_,
    check = function(d, where) .ard_part_check(d, "statistics", where),
    cols = c("statistic", "kind", "group", "label", "fmt", "fun", "note", "min_n"),
    read = "tfl_read_ard_statistics", write = "tfl_write_ard_statistics"),
  code_templates = list(
    file = "code_templates.yml", rows = "code_templates", what = "code templates", key = "name",
    unique = "name", required = "name", present = character(), blank = NA_character_,
    check = function(d, where) .code_templates_check(d, where),
    cols = c("name", "code", "note"),
    read = "tfl_read_code_templates", write = "tfl_write_code_templates"),
  setup_code = list(
    file = "setup_code.yml", rows = "setup_code", what = "setup code", key = NULL,
    unique = NULL, required = character(), present = "code",
    blank = c(code = "", note = NA_character_),
    check = function(d, where) .setup_code_check(d, where),
    cols = c("code", "note"),
    read = "tfl_read_setup_code", write = "tfl_write_setup_code"))

# the part's columns, in order
.spec_part_cols <- function(part) .spec_part_files[[part]]$cols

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
  # (kept by the file's path and content: a part is asked for by every
  # report's program and check; one read with a warning is not kept, and an
  # error is never kept)
  md5 <- unname(tools::md5sum(file))
  key <- if (!is.na(md5)) paste(part, file, md5, sep = "\r")
  hit <- if (!is.null(key)) .spec_part_memo[[key]]
  if (!is.null(hit)) return(hit)
  warned <- FALSE
  d <- withCallingHandlers(.spec_part_read_file(file, part, p, fn),
                           warning = function(w) warned <<- TRUE)
  if (!is.null(key) && !warned) {
    if (length(.spec_part_memo) > 200L) rm(list = ls(.spec_part_memo, all.names = TRUE), envir = .spec_part_memo)
    .spec_part_memo[[key]] <- d
  }
  d
}
.spec_part_memo <- new.env(hash = TRUE, parent = emptyenv())

.spec_part_read_file <- function(file, part, p, fn) {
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

# the records as the part's data frame: every column, in the part's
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

# ---- the series' part files (canon 12-12, spec 5-11-11 SR0422) -------------------

# The core series: its folder holds every part file (an extension series,
# canon 12-11, need not hold any)
.core_series <- "tflspec_v1"

# The part files read, by path: list(key = its mtime, value)
.series_part_cache <- new.env(parent = emptyenv())

# part file `f` read and checked (.spec_part_read()), once while it is
# unchanged
.spec_part_cached <- function(f, part) {
  id <- paste(part, normalizePath(f, "/", mustWork = FALSE))
  # (the time as a number: as.character() of a time asks for the time zone,
  # milliseconds on Windows, and a part is asked for at each analysis)
  key <- as.numeric(file.mtime(f))
  hit <- .series_part_cache[[id]]
  if (!is.null(hit) && identical(hit$key, key)) return(hit$value)
  value <- .spec_part_read(f, part)
  assign(id, list(key = key, value = value), envir = .series_part_cache)
  value
}

# The error of a part file a series does not have: the part, the file
# where it should be and how to put it there
.stop_part_missing <- function(part, f, where, fix) {
  p <- .spec_part_files[[part]]
  stop(structure(class = c("tflspec_part_missing", "error", "condition"),
                 list(message = sprintf("%s has no %s: no %s at %s. %s", where, p$what, p$file,
                                        encodeString(f, quote = "'"), fix),
                      call = NULL, part = part, file = f)))
}

# A part as the core series has it, with no study: read through the
# series' folder (tfl_series_dir(): the folders it looks in, then the
# package that has the series), never a path into tflspec; an error when
# that folder has not the file
.series_part <- function(part, series = .core_series) {
  p <- .spec_part_files[[part]]
  dir <- tfl_series_dir(series)
  f <- file.path(dir, p$file)
  if (!file.exists(f)) {
    .stop_part_missing(part, f, sprintf("Series %s (%s)", series, dir),
                       sprintf("Put the series' %s there (the series holds its standards).", p$file))
  }
  .spec_part_cached(f, part)
}

# A part's file in a study's copy of its series (spec/series/<series>/<file>,
# the first copy by name, as tflplanner reads it): its path; an error when
# the study has no copy of a series or its copy has not the file -- there
# is no standard in tflspec to fall back to.  `dir`, the study folder.
.study_part_file <- function(dir, part) {
  p <- .spec_part_files[[part]]
  root <- .study_series_root(dir)
  s <- .study_series_copies(dirname(root))
  if (!length(s)) {
    f <- file.path(root, .core_series, p$file)
    .stop_part_missing(part, f, sprintf("The study %s has no copy of a series and so", dir),
                       sprintf("Copy its series: %s.",
                               sprintf("tflplanner::tfl_copy_templates(%s, series = %s)",
                                       q(dir), q(.core_series))))
  }
  f <- file.path(root, s[1L], p$file)
  if (!file.exists(f)) {
    .stop_part_missing(part, f, sprintf("The study's copy of series %s", s[1L]),
                       sprintf("Copy the series again (the files the study has are kept): %s.",
                               sprintf("tflplanner::tfl_copy_templates(%s, series = %s)", q(dir), q(s[1L]))))
  }
  f
}

# ---- the study's copied standard (tfl_check_spec(), spec 9-1-1-7) --------------

# The `standards =` keys that are part SPEC files, and their parts
.standards_parts <- c(ard_methods = "methods", ard_statistics = "statistics",
                      code_templates = "code_templates")

# The study's copied standard (canon 12-09, 12-12): the part files of its
# series' copy, by path, as `standards =` takes them; a part the copy has
# not is its error (.study_part_file()), kept to be the check's row.
# list() with no study (`dir` NULL: the core series').
.study_standards <- function(dir) {
  if (is.null(dir)) return(list())
  lapply(.standards_parts, function(part) {
    tryCatch(.study_part_file(dir, part), tflspec_part_missing = function(e) e)
  })
}

# The ARD catalogs a study's ARD code is written with (tfl_ard_code(),
# tfl_build_ard(); canon 12-12, SR0422): `statistics` / `methods` as given,
# and one not given, the study's copied standard's part file
# (.study_standards(), as tfl_check_spec()); a part the copy has not stops.
# `dir` NULL (no study folder): as given.  Gives list(statistics, methods).
.study_catalogs <- function(dir, statistics = NULL, methods = NULL) {
  if (!is.null(dir) && (is.null(statistics) || is.null(methods))) {
    std <- .study_standards(dir)
    take <- function(x) if (inherits(x, "condition")) stop(x) else x
    if (is.null(statistics)) statistics <- take(std$ard_statistics)
    if (is.null(methods)) methods <- take(std$ard_methods)
  }
  list(statistics = statistics, methods = methods)
}

# Has the study in `dir` a copy of a series?
.study_has_series <- function(dir) {
  !is.null(dir) && length(.study_series_copies(dirname(.study_series_root(dir)))) > 0L
}

# A part as the study in `dir` has it, its copy's; the core series' with no
# study, or one with no copy
.part_in_study <- function(part, dir = NULL) {
  if (.study_has_series(dir)) .spec_part_cached(.study_part_file(dir, part), part) else .series_part(part)
}

# The ARD methods and statistics of the study in `dir` in use from here (what
# a content's or a program's text reads of them, the Kaplan-Meier fit's
# interval ...), but for one the caller gave already: the values they had,
# for .ctx_set() afterwards.  No study folder, or no copy of a series in it:
# nothing.  A part its copy has not: its error, when it is asked for
# (.catalog_in_use())
.study_catalogs_use <- function(dir) {
  keys <- c("ard_methods", "ard_statistics")
  keys <- keys[vapply(keys, function(k) is.null(.ctx(k)), NA)]
  if (!length(keys) || !.study_has_series(dir)) return(list())
  .ctx_set(lapply(stats::setNames(.standards_parts[keys], keys), function(part) {
    tryCatch(.part_in_study(part, dir), tflspec_part_missing = function(e) e)
  }))
}

# An ARD catalog in use: the caller's or the study's, else (no study) the
# core series'
.catalog_in_use <- function(key) {
  x <- .ctx(key) %||% .series_part(.standards_parts[[key]])
  if (inherits(x, "condition")) stop(x)
  x
}

# `standards` (as tfl_ard_program() takes it) for tfl_check_spec(): each
# part file read and checked against its keys (.spec_part_file()); one that
# does not read, or that the study's copy has not (SR0422), is an `error`
# row (part "file", its file's name), the reports then checked with the
# core series' part.  The options.yml of the study's series copies
# (`dir`, the study folder) against options.yml's keys too.  Gives
# list(standards, rows).
.check_standards_read <- function(standards, dir = NULL) {
  rows <- list(.check_rows())
  for (k in intersect(names(standards), names(.standards_parts))) {
    x <- standards[[k]]
    # (a part the study's copy has not: its error, .study_standards())
    item <- if (inherits(x, "tflspec_part_missing")) basename(x$file) else
      if (is.character(x) && length(x) == 1L) basename(x) else k
    r <- .check_part_rows(x, .standards_parts[[k]], item)
    rows[[length(rows) + 1L]] <- r
    # (one that does not read: NULL, the check goes on with the core series')
    standards[[k]] <- attr(r, "part")
  }
  if (!is.null(dir)) {
    root <- .study_series_root(dir)
    for (s in .study_series_copies(dirname(root))) {
      rows[[length(rows) + 1L]] <- .check_copied_options_rows(root, s)
    }
  }
  list(standards = standards, rows = do.call(rbind, rows))
}

# The row of a part `x` (a path, a data frame, a missing part's error) that does not
# read, none when it does; the part read in the attribute `part`
.check_part_rows <- function(x, part, item) {
  v <- if (inherits(x, "tflspec_part_missing")) x else
    tryCatch(.spec_part_file(x, part), error = function(e) e)
  if (inherits(v, "error")) {
    return(.check_rows(output_id = NA_character_, part = "file", item = item, level = "error",
                       message = .ai_one_line(conditionMessage(v))))
  }
  structure(.check_rows(), part = v)
}

# The rows of the options.yml of the study's copy of series `s` (under `root`)
.check_copied_options_rows <- function(root, s) {
  f <- file.path(root, s, .study_file("options"))
  if (!file.exists(f)) return(.check_rows())
  y <- tryCatch(.yaml_read_spec(f, handlers = .yaml_handlers()), error = function(e) e)
  if (inherits(y, "error")) {
    return(.check_rows(output_id = NA_character_, part = "file", item = basename(f), level = "error",
                       message = paste("the YAML cannot be read:", .ai_one_line(conditionMessage(y)))))
  }
  .spec_keys_check_rows(.options_yml_key_problems(y, file.path(s, basename(f))))
}
