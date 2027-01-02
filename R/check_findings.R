# What a call of tfl_check_findings() tells tfl_check_spec(), and takes back
.check_run <- new.env(parent = emptyenv())
.check_run$study_wide <- NULL
.check_run$last <- NULL

# tfl_check_findings() and tfl_check_key() (spec 5-11-19, SR1411): what
# tfl_check_spec() finds, a report at a time, in the review's table, and the
# key that says a kept result still holds.
#
# For tflplanner's Check screen (4-2-1-2): it asks for a report's findings
# in the background, after the screen is open, keeps them with the report's
# key, and asks again only when the key has changed.  This file adds no
# check: the rows are tfl_check_spec()'s, put in the columns of
# tfl_review_spec() (rule, level, area, sheet / row / field -- the place a
# row names, which the app jumps to).

#' A report's problems as the review's table, and the key of its result
#'
#' `tfl_check_findings()` gives what [tfl_check_spec()] finds for the
#' reports asked for, in the table [tfl_review_spec()] has -- the same
#' columns, so one screen shows both -- and nothing but the rows: no
#' attributes to read.  A row is a problem that stops the report's code
#' (`level` `"error"`), one to look at (`"check"`: a warning or a note of
#' the check) or one the person decides by hand (`"hand"`: what the AI
#' marked to confirm).  The `rule` of a row is the check's own K-number
#' (`"K27"` ...) where the check knows it when it makes the row, else `"CHECKW"` for a warning and `"CHECK"` for the rest; `sheet`,
#' `row` and `field` name the place in the report, in the words
#' [tfl_review_spec()] uses for it (`"analyses"` with the analysis's id and
#' the field, `"cells"` for a `plan_cells()` card, `"header"` with the
#' line, `"codelists"` with the list ...), so a screen can open the step
#' and the card.  A problem of the study as a whole has `output_id` `NA`.
#'
#' `tfl_check_key()` gives, for each report, one short text: the same text
#' as before means that what the check reads is the same, so a result kept
#' under it still holds.  The text is made from the report, the study's
#' own files and parts the check reads (its settings, options, defaults,
#' data rows and populations, code lists, table of contents), the report's
#' series copy -- its templates, styles, cards and the company's own
#' functions -- and the installed versions of tflspec and the packages the
#' check calls.  It does not read the subjects' data.
#'
#' @param study A study as the app has it: a [tfl_read_study_spec()] object
#'   (edits not saved are in it) or the study's folder.  The reports are the
#'   files of its `spec/outputs/`, unless `reports` gives them.
#' @param output_id The reports to check; `NULL` for every report.  An id
#'   the study does not have is an error.
#' @param data `FALSE` (default): the subjects' data is not read, and a
#'   problem that needs it is not made.  `TRUE`: the data is read (as the
#'   study's `adam_levels` say, as in [tfl_check_spec()]) and those
#'   problems are made too.
#' @param study_wide Whether the rows of the study as a whole (its own `!r`
#'   values, its code lists, its data rows) are made too, once whichever
#'   reports are asked for.  `NULL` (default): yes when `output_id` is
#'   `NULL`.  A screen that asks report by report asks for them once, with
#'   `output_id = character()`.
#' @param keep_data `FALSE` (default): each dataset the call reads is read
#'   once and let go when the call ends.  `TRUE`: the datasets stay in memory
#'   for the next calls (whole files; a file whose size or time changed is
#'   read again); a call with `keep_data = FALSE` lets them go.
#' @param reports Reports not saved yet: a list of [tfl_output()] objects (a
#'   named list by id, or a plain list).  They stand in place of the files'
#'   reports of the same id, and a report with a new id is one more.
#' @return `tfl_check_findings()`: a data frame of class `tfl_review`, as
#'   [tfl_review_spec()] gives (`output_id`, `level`, `area`, `sheet`,
#'   `row`, `field`, `message`, `template`, `hint`, `rule`, `draft`, `args`,
#'   `fix`), one row a problem, errors first; zero rows when the reports
#'   have none.  `tfl_check_key()`: a named character vector, a text of 16
#'   characters for each report, named by its id.
#' @examples
#' d <- system.file("extdata", "spec-yaml", package = "tflspec")
#' tfl_check_findings(d)
#' tfl_check_key(d)
#' @seealso [tfl_check_spec()], [tfl_review_spec()]
#' @export
tfl_check_findings <- function(study, output_id = NULL, data = FALSE,
                               study_wide = NULL, reports = NULL, keep_data = FALSE) {
  if (!is.null(output_id) && !is.character(output_id)) {
    .ard_stop("tfl_check_findings(): `output_id` is the ids of the reports, or NULL.")
  }
  study_wide <- study_wide %||% is.null(output_id)
  reports <- .findings_reports(reports)
  study <- .findings_study(study)
  opened <- .outputs_once_open()
  if (opened) on.exit(.outputs_once_close(), add = TRUE)
  was <- .outputs_once$override
  .outputs_once$override <- reports
  on.exit(.outputs_once$override <- was, add = TRUE)
  # (each dataset is read once for the call, and for the next ones too with
  # `keep_data`: a changed file is read again)
  end_keep <- .data_keep_open(keep_data)
  on.exit(end_keep(), add = TRUE)
  end_yaml <- .findings_keep_yaml()
  on.exit(end_yaml(), add = TRUE)
  # (the warning of a code list no step uses is given once a session; the
  # findings are the same on every call)
  rm(list = ls(.cl_unused_memo, all.names = TRUE), envir = .cl_unused_memo)
  .check_run$study_wide <- isTRUE(study_wide)
  .check_run$last <- NULL
  on.exit({ .check_run$study_wide <- NULL; .check_run$last <- NULL }, add = TRUE)
  p <- tfl_check_spec(study, output_id = output_id, build = FALSE,
                      adam = if (isTRUE(data)) TRUE else FALSE)
  .check_as_review(.check_run$last$rows, .check_run$last$reports, attr(p, "kinds"))
}

#' @rdname tfl_check_findings
#' @export
tfl_check_key <- function(study, output_id = NULL, reports = NULL) {
  reports <- .findings_reports(reports)
  study <- .findings_study(study)
  opened <- .outputs_once_open()
  if (opened) on.exit(.outputs_once_close(), add = TRUE)
  was <- .outputs_once$override
  .outputs_once$override <- reports
  on.exit(.outputs_once$override <- was, add = TRUE)
  end_yaml <- .findings_keep_yaml()
  on.exit(end_yaml(), add = TRUE)
  outs <- if (!is.null(study$dir) && dir.exists(.outputs_dir(study$dir))) {
    tryCatch(tfl_read_outputs(study$dir, skip_bad = TRUE), error = function(e) list())
  } else {
    list()
  }
  ids <- output_id %||% names(outs)
  miss <- setdiff(ids, names(outs))
  if (length(miss)) {
    .ard_stop(sprintf("tfl_check_key(): no report %s in the study.", paste(sQuote(miss), collapse = ", ")))
  }
  # what every report's check reads of the study (hashed once)
  common <- rlang::hash(list(
    study[setdiff(names(study), c("dir", "toc"))],
    .check_versions_text(),
    as.character(.pkg_version("tflspec"))))
  toc <- study$toc
  series_hash <- list()
  one <- function(id) {
    o <- outs[[id]]
    sr <- .report_series_name(o)
    if (!is.na(sr) && is.null(series_hash[[sr]])) series_hash[[sr]] <<- .series_copy_hash(study, sr)
    t_row <- if (is.data.frame(toc) && "output_id" %in% names(toc)) toc[toc$output_id %in% id, , drop = FALSE] else toc
    substr(rlang::hash(list(common, o, t_row, if (!is.na(sr)) series_hash[[sr]])), 1L, 16L)
  }
  out <- vapply(ids, one, "")
  names(out) <- ids
  out
}

# The pass's keeps: the report files read once for the process (a file's text
# is its key), switched on for the call
.findings_keep_yaml <- function() {
  was <- .yaml_kept$on
  .yaml_kept$on <- TRUE
  op <- options()
  op <- op[grepl("^tflspec[.]", names(op)) & !names(op) %in% .sheets_memo_skip]
  .yaml_kept$opts <- rlang::hash(op[order(names(op))])
  function() .yaml_kept$on <- was
}

# `reports` as a named list of tfl_output
.findings_reports <- function(reports) {
  if (is.null(reports)) return(NULL)
  if (inherits(reports, "tfl_output")) reports <- list(reports)
  ok <- is.list(reports) && all(vapply(reports, inherits, NA, what = "tfl_output"))
  if (!ok) .ard_stop("tfl_check_findings(): `reports` is a list of tfl_output objects.")
  names(reports) <- vapply(reports, function(o) as.character(o$id), "")
  reports
}

# `study` as a tfl_study_spec: the folder read, an object as it is
.findings_study <- function(study) {
  if (inherits(study, "tfl_study_spec")) return(study)
  if (is.character(study) && length(study) == 1L) {
    return(tryCatch(tfl_read_study_spec(study), tflspec_spec_keys = function(e) e$spec))
  }
  .ard_stop("tfl_check_findings(): `study` is a study read with tfl_read_study_spec(), or its folder.")
}

# the installed versions the check's result depends on, as one text
.check_versions_text <- function() {
  v <- .check_versions()
  paste(v$package, v$installed, collapse = " ")
}

# the series a report's template belongs to (`tflspec_v1/t_summary`), NA for none
.report_series_name <- function(o) {
  nm <- tryCatch(.tpl_spec_of(o)$name, error = function(e) NULL)
  nm <- as.character(unlist(nm))
  nm <- nm[!is.na(nm) & grepl("/", nm, fixed = TRUE)]
  if (length(nm)) sub("/.*$", "", nm[1L]) else NA_character_
}

# the md5 of every file of the study's copy of a series (its templates,
# styles, cards, ARD parts and the company's own functions), as one hash
.series_copy_hash <- function(study, series) {
  dir <- file.path(study$dir %||% "", "spec", "series", series)
  if (!dir.exists(dir)) return(NA_character_)
  f <- sort(list.files(dir, recursive = TRUE), method = "radix")
  rlang::hash(list(f, unname(tools::md5sum(file.path(dir, f)))))
}

# ---- tfl_check_spec()'s rows in the review's columns -------------------------

# A check row's fields for the review where the check made them (a row's own
# place, its fixed sentence and its values: R/check_spec_where_values.R), kept
# for the run by the row's report, item and message
.check_field_key <- function(row) paste(row$output_id, row$item, row$message, sep = "\r")

# the review's level of a check row's: an error stops the code; a warning or
# a note is to be looked at; what the AI marked to confirm is for the person
.check_review_level <- function(level) {
  ifelse(level == "error", "error", ifelse(level == "check", "hand", "check"))
}

# `p`: tfl_check_spec()'s rows; `reports`: the reports as read (by id), for
# the place of an ARD row; `kinds`: each report's kind
.check_as_review <- function(p, reports, kinds) {
  if (!NROW(p)) return(.review_finish(.rv("S01", message = "x")[0L, , drop = FALSE]))
  rows <- lapply(seq_len(nrow(p)), function(i) {
    id <- p$output_id[i]
    msg <- p$message[i]
    where <- .check_place(p$part[i], p$item[i], if (is.na(id)) NULL else reports[[id]],
                          if (is.na(id)) NA_character_ else kinds[[id]] %||% NA_character_, msg)
    # (the report's id is a column of its own: not said again at the start)
    if (!is.na(id) && startsWith(msg, paste0(id, ": "))) msg <- substring(msg, nchar(id) + 3L)
    # (a row with its fields: its own place, the fixed sentence and its values)
    f <- .check_run$fields[[.check_field_key(p[i, ])]]
    if (!is.null(f) && !is.null(f$sheet)) {
      where$sheet <- f$sheet
      where$row <- f$row
      where$field <- f$field
    }
    .rv(if (!is.na(p$rule[i])) p$rule[i] else if (p$level[i] == "warning") "CHECKW" else "CHECK", output_id = id,
        sheet = where$sheet, row = where$row, field = where$field,
        level = .check_review_level(p$level[i]), area = where$area,
        message = if (is.null(f)) msg else do.call(sprintf, c(list(f$template), as.list(f$args))),
        hint = "", template = if (is.null(f)) "%s" else f$template,
        args = if (is.null(f)) msg else f$args)
  })
  .review_finish(do.call(rbind, rows))
}

# The place of a check row in the review's words: the area, and the sheet,
# row and field a screen opens.  What the row's `item` holds depends on its
# `part` (tfl_check_spec()): an ARD row's `A1 / where` or `A1$by`; a
# content card's `plan_cells(arg)`; a page row's `header 1: {TOKEN}`.
.check_place <- function(part, item, report, kind, message = "") {
  kind <- if (is.na(kind) || !nzchar(kind)) "table" else kind
  place <- function(area, sheet = "", row = "", field = "") {
    list(area = area, sheet = sheet, row = row, field = field)
  }
  item <- if (is.na(item)) "" else item
  split_at <- function(x) {
    m <- regmatches(x, regexec("^(.*?)(?: / |[$])(.+)$", x, perl = TRUE))[[1L]]
    if (length(m)) list(row = m[2L], field = m[3L]) else list(row = "", field = x)
  }
  switch(part,
    ard = , analysis = {
      a <- split_at(item)
      # (the data check's row: item `analysis CONT`, the field in the sentence,
      # "analysis CONT: `variables` AGEX is not a column ...")
      m <- regmatches(item, regexec("^analysis (.+)$", item))[[1L]]
      if (length(m)) {
        f <- regmatches(message, regexec("analysis [^:]+: `([A-Za-z_]+)`", message))[[1L]]
        a <- list(row = m[2L], field = if (length(f)) f[2L] else "")
      }
      if (!nzchar(a$row)) {
        m <- regmatches(message, regexec("analysis ([A-Za-z0-9_.-]+):", message))[[1L]]
        if (length(m)) a$row <- m[2L]
      }
      # (a data row's: item `analysis_data adsl_sub`, or a row the report has)
      m <- regmatches(item, regexec("^analysis_data (.+)$", item))[[1L]]
      if (length(m)) a <- list(row = m[2L], field = "")
      ids <- as.character(unlist(lapply(report$ard$analysis_data, function(e) e[["id"]])))
      place("ard", if (length(m) || a$row %in% ids) "analysis_data" else "analyses", a$row, a$field)
    },
    content = {
      fn <- sub("[(].*$", "", item)
      arg <- if (grepl("[(]", item)) sub("^[^(]*[(](.*)[)]$", "\\1", item) else ""
      sheet <- c(plan_variables = "variables", plan_cells = "cells", plan_digits = "digits",
                 plan_columns = "columns", plan_layout = "layout", table_plan = "tables")[fn]
      if (is.na(sheet)) sheet <- if (identical(kind, "figure")) "report" else if (identical(kind, "listing")) "listings" else ""
      place(kind, unname(sheet), "", arg)
    },
    page = {
      m <- regmatches(item, regexec("^(header|footer|titles|footnotes) ?([0-9]*)", item))[[1L]]
      tok <- regmatches(item, regexec("[{]([A-Za-z0-9_]+)[}]", item))[[1L]]
      if (length(m)) place(kind, m[2L], m[3L], "")
      else if (length(tok)) place(kind, "tokens", tok[2L], "")
      else place(kind, "page", "", item)
    },
    figure = place("figure", "report", "", item),
    program = place("program", "", "", item),
    data = {
      # (the study's own data rows have no report; a report's are its own)
      if (is.null(report)) {
        k <- regmatches(item, regexec("^(population|record|dataset)s? ?(.*)$", item))[[1L]]
        place("data", if (length(k) && identical(k[2L], "population")) "populations" else "datasets",
              if (length(k)) k[3L] else "", "")
      } else {
        # (`data$adsl_sub`: the analysis set of a row the report has)
        f <- sub("^(data|toc)([$]|$)", "", item)
        own <- f %in% as.character(unlist(lapply(.data_rows(report), function(e) e[["id"]])))
        place("ard", "analysis_data", if (own) f else "", if (own) "population" else f)
      }
    },
    codelists = place("codelists", "codelists", sub("^codelists: ?", "", item), ""),
    report = place("spec", "report", "", item),
    template = {
      # (a template report's own data row or analysis: `data: x`, `analysis: A, B: data`)
      m <- regmatches(item, regexec("^(data|analysis): ([^:,]+)(?:.*: ([A-Za-z_]+))?$", item, perl = TRUE))[[1L]]
      if (length(m)) place("ard", if (identical(m[2L], "data")) "analysis_data" else "analyses", m[3L], m[4L])
      else place("spec", "report", "", item)
    },
    file = place("spec", "", "", item),
    study = place("spec", "study", "", item),
    build = place("spec", "", "", item),
    place("spec", "", "", item))
}
