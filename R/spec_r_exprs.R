# ============================================================================
#  The R expressions of a SPEC, as a list (spec 5-11-18, SR1184)
# ----------------------------------------------------------------------------
#  tfl_spec_r_exprs() finds every R expression of a study's or a report's
#  SPEC by tflspec's own knowledge of its format -- the `!r` values where
#  tfl_check_spec()'s walker finds them (R/check_spec_r_parse.R), the
#  fields of R of the data and analysis rows and of a figure's data steps
#  (`!r` or not), the code a figure's cards make of their text, the fields
#  that name a function -- and returns each with its place, its text and
#  its parse (parse(), never run; no data, no package loaded).  A field
#  that names a function says whether the study's series, the function
#  dictionary or the ARD methods register it.  It judges nothing: a check
#  of the expressions (tflplanner's tfl_ai_check_r(), for the drafts an AI
#  writes) is its caller's.  A place it cannot go through is a row of its
#  own (`unreadable`), so a caller can fail closed.
# ============================================================================

#' The R expressions of a SPEC
#'
#' Every R expression of a study's or a report's SPEC, one row each, read
#' but never run (no data, no package loaded): the `!r` values, the fields
#' of R of the data and analysis rows and of a figure's data steps (`!r` or
#' not), the code a figure's cards make of an argument's text, and the
#' fields that name a function.  It judges nothing; a check of the
#' expressions (which functions they call) is the caller's.
#'
#' @param spec A study (its folder, or [tfl_read_study_spec()]'s value):
#'   its own files' R and every report's of its `outputs` folder; or
#'   reports: report files (`.yml`), a folder of them, a report
#'   ([tfl_output()], [tfl_read_output()]) or a list of reports.
#' @param study The study the reports belong to (its folder, or
#'   [tfl_read_study_spec()]'s value), for the functions its copy of the
#'   series registers and its ARD methods (column `registered`); its own
#'   files are not read.  `NULL`: `spec` when it is a study, else the
#'   series' search folders and the core series' methods.
#' @param resolved `TRUE`: each report is also read as its template makes it
#'   (the report resolved, [tfl_resolve_output()], which evaluates nothing),
#'   so that the text a template takes from its arguments and puts into its
#'   own R is a row at the place it lands.  A report that cannot be resolved
#'   is a row `unreadable`.  Needs `study`.  Default `FALSE`.
#' @return A data frame, one row an expression (a string of a list of
#'   strings is a row):
#'   * `output_id`: the report (`NA` for the study's own files);
#'   * `part` and `item`: the place by the file's keys (`data`,
#'     `data$adae_sub$where`; the study's: `study`, `data.yml:
#'     populations$SAF$where`);
#'   * `kind`: `r` (a `!r` value), `field` (a field of R written without
#'     `!r`: `where`, `derive`, `then`, `code`, `args`, `post`, a figure data
#'     step's `where`, `expr`, `code`, `args`), `figure` (the code a figure
#'     card makes of an argument's text, `labels:`), `name` (a field that
#'     names a function: a card, a value `{fn:, package:}`, an analysis'
#'     `method`), `column` (a field of a data or analysis row, or of a row
#'     of data.yml, that names columns, a data set, an analysis set or a row
#'     -- `id`, `parent`, `by`, `variables`, `strata`, `groups`, `dataset`,
#'     `data`, `population`, `population_id`, `from`, `subjects_in`,
#'     `denominator`, `add`, `keep`, `arrange`, `join` ... --:
#'     `expr` the names (of an id, the text), or `NULL` with an `error` when
#'     the text is no plain name (no id); also a name or a number that a
#'     card of tflspec's own puts into
#'     the program as it is, `time` of `km_curves`), `text` (the code a text stands for where a function looks it
#'     up, parses it or evaluates its braces: `fun: median` in
#'     `stat_summary()` is `median()`, a facet's `AVISIT`, `"{f(x)}"` in any
#'     text; `inst/spec/text_code.csv` lists the arguments), `object` (the
#'     name the report gives a data row or an object of its own),
#'     `param` (a template argument whose declared kind is a number,
#'     a yes/no or a choice: `expr` `NULL` with an `error` naming the kind
#'     when the value is not of it; an argument of kind `r` is a `field` row,
#'     read as R), `plain` (the text of any other template argument, which
#'     `resolved = TRUE` finds again where the template puts it into its R)
#'     or `unreadable` (a place or a file that could not be read);
#'   * `text`: the expression's text (a `name` row: the function as
#'     written);
#'   * `expr`: a list column, the parsed expressions (a list: the
#'     statements, or the field's pieces -- `args` and `derive` pieces by
#'     `|`, `post` steps), never evaluated; `NULL` when it does not read;
#'   * `error`: why `expr` is `NULL` (the parser's message; of a `text`
#'     row, that the text is known only when the program runs), else `NA`;
#'   * `package` (a `name` row: the function's package, `NA` when not
#'     given) and `registered` (a `name` row: `TRUE` when the study's
#'     series functions, or the function dictionary or the ARD methods
#'     tflspec ships (not one a study or an option adds), hold
#'     the function, its package matched); a `text` row: `TRUE` when the
#'     text stands where a function's name is taken and names a described
#'     function of the report's series; `NA` on the other rows.
#'
#'   Its attribute `own_functions` has the functions of the reports' series
#'   by name: `TRUE` one with its description, `FALSE` one without.
#' @seealso [tfl_check_spec()], which reads the same `!r` values for those
#'   that do not read.
#' @examples
#' d <- tempfile("reports")
#' dir.create(d)
#' writeLines(c(
#'   "id: T-1",
#'   "kind: table",
#'   "template: {name: tflspec_v1/t_summary}",
#'   "label: Fictional summary",
#'   "data:",
#'   "  - id: adae_sub",
#'   "    from: ADAE",
#'   "    where: !r TRTEMFL == \"Y\"",
#'   "    derive: 'AGEGR = ifelse(AGE >= 65, \">=65\", \"<65\")'",
#'   "analysis:",
#'   "  - {id: A1, method: continuous, data: adae_sub, variables: [AGE]}"),
#'   file.path(d, "T-1.yml"))
#' tfl_spec_r_exprs(d)[, c("item", "kind", "text", "registered")]
#' @export
tfl_spec_r_exprs <- function(spec, study = NULL, resolved = FALSE) {
  rows <- list(.r_exprs_rows())
  outs <- list()
  st <- NULL
  if (inherits(spec, "tfl_study_spec")) {
    st <- spec
  } else if (is.character(spec) && length(spec) == 1L && dir.exists(spec) &&
             file.exists(.study_path("study", spec))) {
    # (a study with keys its files do not take: read without them)
    st <- tryCatch(tfl_read_study_spec(spec), tflspec_spec_keys = function(e) e$spec,
                   error = function(e) e)
    if (inherits(st, "error")) {
      return(.r_exprs_rows(NA_character_, "study", .study_file("study"), "unreadable",
                           error = .ai_one_line(conditionMessage(st))))
    }
  }
  if (!is.null(st)) {
    if (is.null(study)) study <- st
    rows[[length(rows) + 1L]] <- .r_exprs_study(st)
    out_dir <- if (!is.null(st$dir)) .outputs_dir(st$dir)
    spec <- if (!is.null(out_dir) && dir.exists(out_dir)) out_dir else character()
  }
  if (is.character(spec)) {
    files <- unlist(lapply(spec, function(p) {
      if (dir.exists(p)) list.files(p, "\\.ya?ml$", recursive = TRUE, full.names = TRUE) else p
    }))
    for (f in files) {
      r <- tryCatch(tfl_read_output(f), error = function(e) e)
      # (a file the report reader refuses -- an id written another way, a
      # key it does not take -- is still read, as its YAML reads)
      if (inherits(r, "error")) {
        y <- tryCatch(.yaml_read_spec(f, handlers = .yaml_handlers()), error = function(e) e)
        if (is.list(y) && !inherits(y, "error")) {
          if (is.null(y$id)) y$id <- sub("\\.ya?ml$", "", basename(f))
          outs <- c(outs, list(y))
          next
        }
        rows[[length(rows) + 1L]] <- .r_exprs_rows(
          sub("\\.ya?ml$", "", basename(f)), "file", basename(f), "unreadable",
          error = paste("the YAML cannot be read as a report file:", .ai_one_line(conditionMessage(r))))
        next
      }
      outs <- c(outs, if (inherits(r, "tfl_output")) list(r) else r)
    }
  } else if (inherits(spec, "tfl_output")) {
    outs <- list(spec)
  } else if (is.list(spec)) {
    outs <- spec
  } else {
    .ard_stop("tfl_spec_r_exprs(): `spec` is a study, report files, a folder, a report or a list of reports.")
  }
  study_dir <- .series_study_dir(study)
  methods <- .r_exprs_methods(study_dir)
  for (i in seq_along(outs)) {
    o <- outs[[i]]
    id <- as.character(unlist(o$id %||% names(outs)[i] %||% i))[1L]
    # (a report it cannot go through is a row of its own)
    rows[[length(rows) + 1L]] <- tryCatch(
      .r_exprs_report(o, id, study_dir, methods),
      error = function(e) .r_exprs_rows(id, "file", id, "unreadable", error = paste(
        "the R of the report could not be read:", .ai_one_line(conditionMessage(e)))))
    if (isTRUE(resolved)) rows[[length(rows) + 1L]] <- .r_exprs_resolved(o, id, study, study_dir, methods, rows[[length(rows)]])
  }
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  attr(out, "own_functions") <- .r_exprs_own(outs, study_dir)
  out
}

# The functions of the reports' series, by name: TRUE one with its description
# (`@section tflspec:`), FALSE one without; attribute `wrong`, by its name, what
# is wrong with a file of the series' R/ that does not read
.r_exprs_own <- function(outs, study_dir) {
  out <- stats::setNames(logical(), character())
  wrong <- character()
  for (o in outs) {
    fns <- tryCatch(.series_fns_for(o, study_dir), error = function(e) NULL)
    out[attr(fns, "undefined")] <- FALSE
    out[sub("^.*::", "", names(fns))] <- TRUE
    wrong[names(attr(fns, "wrong"))] <- unname(attr(fns, "wrong"))
  }
  if (length(wrong)) attr(out, "wrong") <- wrong
  out
}

# The rows: `expr` a list column (one element a row: a list of expressions,
# or NULL); `package` and `registered` NA but on `name` rows
.r_exprs_rows <- function(output_id = character(), part = character(), item = character(),
                          kind = character(), text = NA_character_, expr = NULL,
                          error = NA_character_, package = NA_character_, registered = NA) {
  n <- length(item)
  out <- data.frame(output_id = rep(as.character(output_id), length.out = n),
                    part = rep(as.character(part), length.out = n), item = as.character(item),
                    kind = rep(as.character(kind), length.out = n),
                    text = rep(as.character(text), length.out = n), stringsAsFactors = FALSE)
  out$expr <- if (n) rep(list(expr), length.out = n) else list()
  out$error <- rep(as.character(error), length.out = n)
  out$package <- rep(as.character(package), length.out = n)
  out$registered <- rep(as.logical(registered), length.out = n)
  out
}

# One leaf's row (.r_report_leaves(), .r_study_roots(), .r_exprs_leaves()):
# a place that could not be read; a figure card's expression; else the
# text parsed by its slot's kinds
.r_exprs_leaf_row <- function(lf, output_id, part, item) {
  if (!is.null(lf$error)) return(.r_exprs_rows(output_id, part, item, "unreadable", error = lf$error))
  if (!is.null(lf$lang)) {
    shown <- paste(deparse(lf$lang[[1L]], width.cutoff = 500L), collapse = "\n")
    return(.r_exprs_rows(output_id, part, item, "figure", shown, expr = lf$lang))
  }
  ex <- .r_exprs_parse(lf$text, lf$kinds)
  kind <- if (isTRUE(lf$tagged)) "r" else "field"
  if (is.character(ex)) return(.r_exprs_rows(output_id, part, item, kind, lf$text, error = ex))
  .r_exprs_rows(output_id, part, item, kind, lf$text, expr = ex)
}

# The study's own files' rows: `output_id` NA, `part` "study", `item` the
# file and the place (`data.yml: populations$SAF$where`); a part that could
# not be read is a row
.r_exprs_study <- function(study) {
  rows <- list(.r_exprs_rows())
  for (r in .r_study_roots(unclass(study), strict = TRUE)) {
    lv <- tryCatch(r$leaves(), error = function(e) list(list(at = r$key, error = .ai_one_line(conditionMessage(e)))))
    for (lf in lv) {
      rows[[length(rows) + 1L]] <- .r_exprs_leaf_row(lf, NA_character_, "study",
                                                     paste0(r$file, ": ", paste(lf$at, collapse = "$")))
    }
  }
  rows[[length(rows) + 1L]] <- .r_exprs_column_rows(unclass(study)$data, NA_character_)
  do.call(rbind, rows)
}

# The ARD methods and functions that count as registered: those tflspec ships,
# its methods' keywords (the core series') and its function dictionary.  What a
# study, a series or an option adds to these tables registers nothing: a study's
# keyword counts when it calls a shipped function, a shipped keyword that a study
# has call another one does not.  (A function of the study's own series counts by
# its description, .series_fns_for(), and so does a keyword that calls it.)
.r_exprs_methods <- function(study_dir) {
  ship <- function(d) .spec_part_file(d, "methods")[c("method", "call")]
  m <- ship(system.file("series", "tflspec_v1", "ard_methods.yml", package = "tflspec", mustWork = TRUE))
  fns <- unique(c(m$call, .ard_catalog_csv("functions.csv")$call))
  fns <- fns[!is.na(fns) & nzchar(fns)]
  own <- if (!is.null(study_dir)) {
    tryCatch(ship(.study_standards(study_dir)$ard_methods), error = function(e) NULL)
  }
  if (is.data.frame(own)) m <- rbind(m[!m$method %in% own$method, , drop = FALSE], own)
  ok <- m$call %in% fns
  # (`calls`: the other keywords' functions, for one the series itself describes)
  structure(unique(c(as.character(m$method)[ok], fns)), calls = stats::setNames(as.character(m$call), m$method)[!ok])
}

# One report's rows
.r_exprs_report <- function(o, id, study_dir, methods) {
  x <- unclass(o)
  fns <- tryCatch(.series_fns_for(o, study_dir), error = function(e) NULL)
  rows <- list(.r_exprs_rows())
  # the R: the walker's places (.r_report_leaves()), a figure's data steps,
  # and the code a figure's cards make of their text (.fig_item_lang())
  for (lf in .r_exprs_leaves(x)) {
    at <- .r_exprs_place(lf$at)
    rows[[length(rows) + 1L]] <- .r_exprs_leaf_row(lf, id, at[1L], paste(at, collapse = "$"))
  }
  # the texts a function makes code of (R/spec_r_exprs_text.R)
  rows <- c(rows, .r_exprs_text_rows(x, id, names(fns)))
  # the fields that name a function
  seen <- character()
  for (nf in .r_exprs_named(x)) {
    at <- .r_exprs_place(nf$at)
    name <- sub("^.*:::?", "", nf$fn)
    package <- if (grepl("::", nf$fn, fixed = TRUE)) sub(":::?.*$", "", nf$fn) else nf$package
    key <- paste(c(at, nf$fn, package), collapse = "\r")
    if (key %in% seen) next
    seen <- c(seen, key)
    ex <- list(if (is.na(package)) as.name(name) else call("::", as.name(package), as.name(name)))
    rows[[length(rows) + 1L]] <- .r_exprs_rows(
      id, at[1L], paste(at, collapse = "$"), "name", nf$fn, expr = ex, package = package,
      registered = .r_exprs_registered(name, package, nf$method, fns, methods))
  }
  # the names the report gives its own data and objects
  rows[[length(rows) + 1L]] <- .r_exprs_object_rows(x, id)
  # the names and numbers a card of tflspec's own puts into the program as they are
  rows[[length(rows) + 1L]] <- .r_exprs_card_rows(x, id)
  # the fields that name columns, data sets or analysis sets
  rows[[length(rows) + 1L]] <- .r_exprs_column_rows(x, id)
  # the template's arguments, by the kind it declares for each
  rows[[length(rows) + 1L]] <- .r_exprs_param_rows(x, id, study_dir)
  do.call(rbind, rows)
}

# The rows of a report's texts that become code: in the calls its figure's
# cards are written as, in its R, and the braces of every other text of it.
# A text met twice at one place is once.  `own`: the described functions of
# the report's series
.r_exprs_text_rows <- function(x, id, own = character()) {
  made <- .r_exprs_ids(x)
  leaves <- .r_exprs_leaves(x)
  # (a text that is R is read as R below, its braces no glue)
  is_r <- unlist(lapply(leaves, function(l) l$text))
  found <- list()
  see <- function(at, rows) {
    for (r in rows) {
      r$at <- c(at, r$at)
      found[[length(found) + 1L]] <<- r
    }
  }
  scan <- function(v, at, in_fig = FALSE) {
    if (is.character(v) && !inherits(v, "tfl_r")) {
      for (s in setdiff(as.character(unclass(v)), is_r)) see(at, .text_code_scan(s))
    }
    if (inherits(v, "tfl_r") || !is.list(v)) return(invisible())
    if (!in_fig && isTRUE(tryCatch(.fig_is_figure_fn(v$fn), error = function(e) FALSE))) {
      # (one that cannot be written is a row already, .r_exprs_fig_leaves())
      e <- tryCatch(suppressWarnings(.fig_item_lang(v)), error = function(e) NULL)
      if (is.call(e)) see(c(at, "args"), .text_code_scan(e, made))
      in_fig <- is.call(e)
    }
    nm <- names(v) %||% rep("", length(v))
    # (a map's names are texts too: `labs: {"{f()}": x}`)
    if (!in_fig) for (s in nm) see(at, .text_code_scan(s))
    fn <- vapply(v, function(e) if (is.list(e) && is.character(e$fn)) e$fn[1L] else "", "")
    nm[!nzchar(nm)] <- ifelse(nzchar(fn), fn, as.character(seq_along(v)))[!nzchar(nm)]
    for (i in seq_along(v)) scan(v[[i]], c(at, nm[i]), in_fig)
    invisible()
  }
  for (k in names(x)) scan(x[[k]], k)
  an <- c(if (is.list(x$ard)) x$ard$analyses, if (is.list(x$analysis) && is.null(names(x$analysis))) x$analysis)
  ids <- vapply(an, function(e) as.character(unlist(if (is.list(e)) e$id) %||% NA)[1L], "")
  # the method an `args` is of: its analysis's, or that of its own row of an open
  # sheet (`ards:`), which has the analysis's when it writes none
  method_of <- function(at) {
    n <- length(at)
    s <- if (n >= 3L && at[n - 2L] %in% .ard_open_sheets) at[n - 2L]
    a <- an[match(if (is.null(s)) at[n - 1L] else at[n - 3L], ids)]
    e <- if (length(a) && is.list(a[[1L]])) a[[1L]]
    if (is.null(s)) return(e$method)
    j <- suppressWarnings(as.integer(at[n - 1L]))
    r <- if (is.null(e)) (if (is.list(x$ard) && !is.data.frame(x$ard[[s]])) x$ard[[s]]) else e[[s]]
    r <- if (!is.na(j) && j <= length(r)) r[[j]]
    if (!is.list(r)) return(e$method)
    r$method %||% e$method %||% (if (length(k <- match(as.character(unlist(r$analysis_id))[1L], ids)) && !is.na(k)) an[[k]]$method)
  }
  for (lf in leaves) {
    ex <- if (is.null(lf$error) && is.null(lf$lang)) .r_exprs_parse(lf$text, lf$kinds)
    if (!is.list(ex)) next
    mine <- union(made, .text_made_names(ex))
    if ("args" %in% lf$kinds) {
      ex <- list(.text_method_call(method_of(lf$at), ex))
    }
    for (e in ex) see(lf$at, .text_code_scan(e, mine))
  }
  key <- vapply(found, function(r) paste(c(r$at[1L], r$text, r$error, vapply(r$expr, .fig_deparse, "")), collapse = "\r"), "")
  lapply(found[!duplicated(key)], function(r) {
    at <- .r_exprs_place(r$at)
    .r_exprs_rows(id, at[1L], paste(at, collapse = "$"), "text", r$text, expr = r$expr, error = r$error %||% NA_character_,
                  registered = if (isTRUE(r$name) && .text_is_own(r$text, own)) TRUE else NA)
  })
}

# The names a report gives its own data, objects and content (`id`, `name`)
.r_exprs_ids <- function(x) {
  out <- character()
  scan <- function(v) {
    if (!is.list(v) || inherits(v, "tfl_r")) return(invisible())
    for (k in intersect(c("id", "name"), names(v))) if (is.character(v[[k]])) out <<- c(out, v[[k]])
    lapply(v, scan)
    invisible()
  }
  scan(x[setdiff(names(x), "id")])
  unique(out)
}

# A place as the report file writes it: the read report's `analysis:`
# (analysis_data, analyses) is the file's `data:` and `analysis:`; the
# read report's `ard` as a whole (a place that could not be read), its
# `analysis:`, as the walker places it
.r_exprs_place <- function(at) {
  if (identical(at, "ard")) return("analysis")
  if (length(at) >= 2L && identical(at[1L], "analysis")) {
    if (identical(at[2L], "analysis_data")) return(c("data", at[-(1:2)]))
    if (identical(at[2L], "analyses")) return(c("analysis", at[-(1:2)]))
  }
  at
}

# The texts of a field of R: one string, or each string of a list of them
# (the program pastes them all)
# The R texts of a `where`: a map of variable and value is its R conditions
# (the walk stops at the map: a variable called `code` or `expr` in it is a
# variable, its values are no R), a list holds maps and texts, any other as
# .r_exprs_texts().  A map that cannot be read says so elsewhere (its own error).
.r_where_texts <- function(v) {
  is_map <- function(e) is.list(e) && !is.null(names(e)) && length(e) > 0L && !inherits(e, c("tfl_r", "tfl_unset", "tfl_empty"))
  one <- function(e) if (is_map(e)) tryCatch(unname(.where_map_r(e)), error = function(err) character()) else .r_exprs_texts(e)
  if (is.list(v) && is.null(names(v)) && !inherits(v, "tfl_r")) return(unlist(lapply(v, one), use.names = FALSE) %||% character())
  one(v)
}

.r_exprs_texts <- function(v) {
  if (is.list(v) && !inherits(v, "tfl_r")) v <- unlist(v, use.names = FALSE)
  if (!is.character(v)) return(character())
  v <- as.character(unclass(v))
  v[!is.na(v) & nzchar(trimws(v))]
}

# The R of a report: the walker's leaves (strict: a list of strings in a
# field of R is each string; a key the walker cannot go through is a leaf
# with an `error`), a figure's data steps' fields of R (`where`, `expr`,
# `code`: R; `args`: `name = value` pieces between `|`), `!r` or not, and
# the arguments a figure's cards make code of (.r_exprs_fig_leaves()).  A
# text met twice at one place is once.
.r_exprs_leaves <- function(x) {
  lv <- .r_report_leaves(x, strict = TRUE)
  # (a report as its YAML reads, not read as a report: its `analysis:` rows
  # by their fields of R too)
  if (is.list(x$analysis) && is.null(names(x$analysis)) && all(vapply(x$analysis, is.list, NA))) {
    lv <- Filter(function(l) !identical(l$at[1L], "analysis"), lv)
    lv <- c(lv, tryCatch(.r_entry_leaves(x$analysis, "analysis", strict = TRUE),
                         error = function(e) list(list(at = "analysis", error = .ai_one_line(conditionMessage(e))))))
  }
  steps <- if (is.list(x$data) && !is.null(names(x$data))) x$data$steps
  if (is.list(steps)) {
    for (i in seq_along(steps)) {
      s <- steps[[i]]
      if (!is.list(s) || inherits(s, "tfl_r")) next
      key <- as.character(unlist(s$name %||% i))[1L]
      for (f in intersect(names(s), c("where", "expr", "code", "args"))) {
        v <- s[[f]]
        for (t in if (identical(f, "where")) .r_where_texts(v) else .r_exprs_texts(v)) {
          lv[[length(lv) + 1L]] <- list(at = c("data", "steps", key, f), text = t,
                                        kinds = if (identical(f, "args")) "named" else "code",
                                        tagged = inherits(v, "tfl_r"))
        }
      }
    }
  }
  lv <- c(lv, .r_exprs_card_leaves(x), .r_exprs_fig_leaves(x))
  key <- vapply(lv, function(l) paste(c(l$at, l$text, l$error, if (!is.null(l$lang)) deparse(l$lang)),
                                      collapse = "\r"), "")
  lv[!duplicated(key)]
}

# The texts of a report's content the program pastes in as code, `!r` or not:
# a card of R code (`layer_code: {code}`, an item that is R), and the name of
# the data it starts from (`rework: {object}`, a named object's `from:`) or
# of a named object, where it is no plain name
.r_exprs_card_leaves <- function(x) {
  out <- list()
  add <- function(at, v, name = FALSE) {
    for (t in .r_exprs_texts(v)) {
      if (name && grepl(.fld_rx_name, trimws(t))) next
      out[[length(out) + 1L]] <<- list(at = at, text = t, kinds = "code", tagged = inherits(v, "tfl_r"))
    }
  }
  if (is.list(x$data) && !is.null(names(x$data))) add(c("data", "object"), x$data$object, name = TRUE)
  scan <- function(v, at) {
    if (inherits(v, "tfl_r") || !is.list(v)) return(invisible())
    fn <- if (is.character(v$fn)) .schema_fn_name(v$fn[1L]) else ""
    a <- if (is.list(v$args)) v$args else list()
    t <- .text_code_args(fn)
    for (k in intersect(t$arg[t$kind == "r"], names(a))) add(c(at, "args", k), a[[k]])
    if (is.list(v$items)) {
      add(c(at, "from"), v[["input"]], name = TRUE)
      add(at, v$fn, name = TRUE)
    }
    nm <- names(v) %||% rep("", length(v))
    f <- vapply(v, function(e) if (is.list(e) && is.character(e$fn)) e$fn[1L] else "", "")
    nm[!nzchar(nm)] <- ifelse(nzchar(f), f, as.character(seq_along(v)))[!nzchar(nm)]
    for (i in seq_along(v)) scan(v[[i]], c(at, nm[i]))
    invisible()
  }
  scan(x$content, "content")
  out
}

# The names of the program's own objects a report gives, as rows of the kind
# `object`: a data row's `id` (and `new_id`), an analysis row's `name`, and its
# `id` where it is a value or a model, a named object of the content.  One that
# is a function's name would stand for it in the R after it
.r_exprs_object_rows <- function(x, id) {
  rows <- list(.r_exprs_rows())
  add <- function(at, v) {
    if (!is.character(v) || length(v) != 1L || is.na(v) || !nzchar(v) || inherits(v, "tfl_r")) return(invisible())
    rows[[length(rows) + 1L]] <<- .r_exprs_rows(id, at[1L], paste(at, collapse = "$"), "object", v, expr = list(as.name(v)))
  }
  each <- function(l, f) if (is.list(l) && is.null(names(l))) for (e in l) if (is.list(e) && !inherits(e, "tfl_r")) f(e, as.character(unlist(e$id %||% ""))[1L])
  for (l in list(x$data, if (is.list(x$ard)) x$ard$analysis_data)) each(l, function(e, k) for (f in c("id", "new_id")) add(c("data", k, f), e[[f]]))
  for (l in list(x$analysis, if (is.list(x$ard)) x$ard$analyses)) each(l, function(e, k) {
    add(c("analysis", k, "name"), e$name)
    if (is.character(e$type) && !e$type[1L] %in% "ard") add(c("analysis", k, "id"), e$id)
  })
  each(x$content, function(e, k) if (is.list(e$items)) add(c("content", as.character(e$fn)[1L]), e$fn))
  out <- do.call(rbind, rows)
  out[!duplicated(out[c("item", "text")]), , drop = FALSE]
}

# The arguments of tflspec's own cards that their writers put into the program
# as they are (inst/spec/text_code.csv, `column` and `number`), as rows of the
# kind `column`: the names, or `expr` NULL and an `error` for a text that is no
# plain name (no number).  A card as it is read, `{fn, args}`, or as its YAML
# has it, `- km_curves: {time: AVAL}`
.r_exprs_card_rows <- function(x, id) {
  rows <- list(.r_exprs_rows())
  card <- function(fn, a, at) {
    t <- .text_code_args(.schema_fn_name(fn))
    t <- t[t$kind %in% c("column", "number"), , drop = FALSE]
    for (k in intersect(t$arg, names(a))) {
      v <- a[[k]]
      if (inherits(v, "tfl_r") || inherits(v, "tfl_unset")) next
      number <- t$kind[t$arg == k] == "number"
      for (s in if (!is.null(names(v))) names(v) else .r_exprs_texts(v)) {
        parts <- if (number) trimws(s) else trimws(strsplit(s, "|", fixed = TRUE)[[1L]])
        ok <- if (number) !is.na(suppressWarnings(as.numeric(parts))) else grepl(.fld_rx_name, parts)
        item <- paste(c(at, "args", k), collapse = "$")
        rows[[length(rows) + 1L]] <<- if (length(ok) && all(ok)) {
          .r_exprs_rows(id, at[1L], item, "column", s, expr = if (number) list(as.numeric(parts)) else lapply(parts, as.name))
        } else {
          .r_exprs_rows(id, at[1L], item, "column", s, error = sprintf(
            "`%s` holds `%s`, and only %s may stand there", k, gsub("\\s+", " ", s),
            if (number) "a number" else "a plain name (letters, digits, `.` and `_`)"))
        }
      }
    }
  }
  scan <- function(v, at) {
    if (inherits(v, "tfl_r") || !is.list(v)) return(invisible())
    if (is.character(v$fn) && length(v$fn) == 1L && is.list(v$args)) card(v$fn, v$args, at)
    nm <- names(v) %||% rep("", length(v))
    fn <- vapply(v, function(e) if (is.list(e) && is.character(e$fn)) e$fn[1L] else "", "")
    for (i in seq_along(v)) {
      e <- v[[i]]
      if (nzchar(nm[i]) && is.list(e) && !is.object(e) && !is.null(names(e)) && is.null(e$fn)) card(nm[i], e, c(at, nm[i]))
      scan(e, c(at, if (nzchar(nm[i])) nm[i] else if (nzchar(fn[i])) fn[i] else i))
    }
    invisible()
  }
  scan(x$content, "content")
  do.call(rbind, rows)
}

# The cards of a figure (an item `{fn, args}` of a figure's function) as
# the program writes them (.fig_item_lang()): a text of an argument whose
# type is code (a function by its name, `function(x) ...`, a formula) is
# code there, `!r` or not.  One leaf an argument, its expression as `lang`
# (at the place .r_leaves() gives the argument); a card that cannot be
# written is a leaf with an `error`.
.r_exprs_fig_leaves <- function(x) {
  out <- list()
  scan <- function(v, at) {
    if (inherits(v, "tfl_r") || !is.list(v)) return(invisible())
    fn <- v$fn
    if (is.character(fn) && length(fn) == 1L && !is.na(fn) && is.list(v$args %||% list()) &&
        isTRUE(tryCatch(.fig_is_figure_fn(fn), error = function(e) FALSE))) {
      e <- tryCatch(suppressWarnings(.fig_item_lang(v)), error = function(e) e)
      if (inherits(e, "error")) {
        out[[length(out) + 1L]] <<- list(at = at, error = .ai_one_line(conditionMessage(e)))
      } else if (is.call(e)) {
        a <- as.list(e)[-1L]
        nm <- names(a) %||% rep("", length(a))
        for (i in seq_along(a)) {
          out[[length(out) + 1L]] <<- list(at = c(at, "args", if (nzchar(nm[i])) nm[i] else i),
                                           lang = a[i])
        }
      }
    }
    nm <- names(v) %||% rep("", length(v))
    f <- vapply(v, function(e) if (is.list(e) && is.character(e$fn)) e$fn[1L] else "", "")
    nm[!nzchar(nm)] <- ifelse(nzchar(f), f, as.character(seq_along(v)))[!nzchar(nm)]
    for (i in seq_along(v)) scan(v[[i]], c(at, nm[i]))
    invisible()
  }
  for (k in names(x)) scan(x[[k]], k)
  out
}

# The expressions of a text, by the kinds of its slot (as
# .r_parse_problem() reads them): `args` a call's arguments; `derive` and
# `named` pieces between `|`, each `name = expression`; `post` steps
# between `|`; else R.  The parser's message when it does not read.
.r_exprs_parse <- function(text, kinds = character()) {
  rd <- function(t) parse(text = t, keep.source = FALSE)
  tryCatch({
    if ("args" %in% kinds) {
      as.list(rd(paste0("f(", text, "\n)"))[[1L]])[-1L]
    } else if (any(c("derive", "named") %in% kinds)) {
      unlist(lapply(.split_bar(text), function(p) as.list(rd(sprintf("list(%s)", p))[[1L]])[-1L]),
             recursive = FALSE)
    } else if ("post" %in% kinds) {
      unlist(lapply(.split_post(text), function(p) as.list(rd(p))), recursive = FALSE)
    } else {
      as.list(rd(text))
    }
  }, error = function(e) .r_parse_message(conditionMessage(e), text))
}

# Every field of a report that names a function: an item or value with a
# `fn` (and its `package`), and an analysis' `method`.  Its place (an item
# without a name by its function's, as the walker), the name, the package
# (NA) and whether it is a method.
.r_exprs_named <- function(x) {
  out <- list()
  scan <- function(v, at) {
    if (inherits(v, "tfl_r") || !is.list(v)) return(invisible())
    if (is.character(v$fn) && length(v$fn) == 1L && !is.na(v$fn) && nzchar(v$fn)) {
      pk <- if (is.character(v$package) && length(v$package) == 1L) v$package else NA_character_
      out[[length(out) + 1L]] <<- list(at = at, fn = v$fn, package = pk, method = FALSE)
    }
    # (a card in its short form, as a report's YAML writes it, not read as a
    # report: `content: [- readLines: {con: a}]`, a map of one key)
    if (identical(at[1L], "content") && is.null(names(v))) {
      for (i in seq_along(v)) {
        e <- v[[i]]
        k <- names(e)
        if (is.list(e) && !inherits(e, "tfl_r") && length(e) == 1L && length(k) == 1L && nzchar(k) &&
            is.null(e$fn)) {
          out[[length(out) + 1L]] <<- list(at = c(at, k), fn = k, package = NA_character_, method = FALSE)
        }
      }
    }
    nm <- names(v) %||% rep("", length(v))
    fn <- vapply(v, function(e) if (is.list(e) && is.character(e$fn)) e$fn[1L] else "", "")
    nm[!nzchar(nm)] <- ifelse(nzchar(fn), fn, as.character(seq_along(v)))[!nzchar(nm)]
    for (i in seq_along(v)) scan(v[[i]], c(at, nm[i]))
    invisible()
  }
  for (k in names(x)) scan(x[[k]], k)
  one <- function(m, at) {
    if (!is.character(m) || length(m) != 1L || is.na(m) || !nzchar(m) || inherits(m, "tfl_r")) return(invisible())
    out[[length(out) + 1L]] <<- list(at = c(at, "method"), fn = m, package = NA_character_, method = TRUE)
  }
  an <- if (is.list(x$ard)) x$ard$analyses
  # (a report as its YAML reads: its `analysis:` rows)
  raw <- is.list(x$analysis) && is.null(names(x$analysis))
  if (raw) an <- x$analysis
  for (i in seq_along(an)) {
    e <- an[[i]]
    if (!is.list(e)) next
    key <- as.character(unlist(e$id %||% i))[1L]
    one(e$method, c("analysis", if (!raw) "analyses", key))
    # (the rows it has of its own)
    for (s in .ard_open_sheets) for (j in seq_along(e[[s]])) {
      if (is.list(e[[s]][[j]])) one(e[[s]][[j]]$method, c("analysis", if (!raw) "analyses", key, s, j))
    }
  }
  for (s in .ard_open_sheets) {
    v <- if (is.list(x$ard)) x$ard[[s]]
    if (is.data.frame(v)) v <- lapply(seq_len(nrow(v)), function(j) as.list(v[j, , drop = FALSE]))
    for (j in seq_along(v)) if (is.list(v[[j]])) one(v[[j]]$method, c("analysis", s, j))
  }
  out
}

# Is a function registered: an ARD method or function (a method), the
# function dictionary's (its package the entry's), or the series' (`fns`)
.r_exprs_registered <- function(name, package, method, fns, methods) {
  full <- if (is.na(package)) name else paste0(package, "::", name)
  # (a method's keyword is registered without a package; with one, only the
  # pair the catalog names: `tools::continuous` is not `continuous`)
  if (method && (full %in% methods || (is.na(package) && name %in% methods))) return(TRUE)
  if (full %in% methods) return(TRUE)
  ent <- .schema_all()[[name]]
  if (!is.null(ent) && (is.na(package) || identical(package, ent$package %||% "rtfreporter"))) return(TRUE)
  # (a figure's content function: `- km_curves: {time: AVAL, by: TRT01A}`)
  if (!method && name %in% names(.fig_content_table()) && package %in% c(NA, "tflspec")) return(TRUE)
  if (length(fns)) {
    k <- names(fns)
    if (full %in% k || (is.na(package) && name %in% sub("^.*::", "", k))) return(TRUE)
    if (method && is.na(package) && isTRUE(attr(methods, "calls")[name] %in% k)) return(TRUE)
  }
  FALSE
}
