# A run's reports combined into one RTF with a table of contents
# (tflspec#1360, tflplanner spec 5-7-5).  The SPEC's part only: which
# reports, in what order, with what TOC line, and which RTF is each one's.
# Runs and their records are tflplanner's (PRINCIPLES 1.43): no home is read
# and no run is picked here; the caller gives the folder (or files) of RTFs.

#' Combine a study's report RTFs into one RTF with a table of contents
#'
#' `tfl_combine_rtf()` puts the RTF files of a study's reports into one RTF
#' file, a cover and a table of contents first when asked, with
#' [rtfreporter::assemble_rtf()].  It does not pick a run: the caller (such as
#' tflplanner) gives a run's folder of RTFs and the output file.  With no `output_file` it writes nothing and
#' lists the reports (what a screen shows to choose from).
#'
#' * **The reports and their order:** the study's reports in the order of
#'   their numbers (`"Table 14.1.1"`, below), the numbers' digits read as
#'   numbers: `"Table 14.1.2"` before `"Table 14.1.10"`, otherwise in plain
#'   string order (`"Figure"` before `"Listing"` before `"Table"`); a report
#'   with no number by its id.  With
#'   `set`, only the reports whose TOC entry names that report set
#'   (`sets:`).  With `output_ids`, only those reports, in that order; with
#'   `set` too, those of `output_ids` that are in the set, in `output_ids`'
#'   order.  An id that is not a report of the study is an error that names
#'   it.
#' * **Each report's RTF:** the file whose name is the one the report's
#'   program writes ([tfl_report_path()]'s file name), in `rtf_dir`.
#' * **The TOC lines:** the report's number (`"Table 14.1.1"`, its
#'   `{OUTPUT_LABEL}`), a space and its title as printed: the lines of the
#'   page's header or titles that print the report's own tokens
#'   (`{OUTPUT_TITLE}`, `{OUTPUT_POPULATION}`; the series' header prints
#'   them), their tokens filled, then the page's own `titles` lines; the
#'   lines joined with a space.  A line that is the number
#'   itself, or whose token the report leaves empty, is left out; when no
#'   line is left, the title is the report's `label`.  With
#'   `toc = FALSE` no table of contents is written.  The table of contents
#'   lists the reports in the file's order.
#' * **A report with no RTF:** without `output_ids`, it is left out of the
#'   file; it is in the result's `missing`, and one message lists them all.
#'   A report named in `output_ids` with no RTF is an error that names it.
#'   When no report has an RTF, it stops.
#' * **One RTF:** [rtfreporter::assemble_rtf()] combines two files or more.
#'   When only one report is combined, its file is copied to `output_file`
#'   as it is, with a message: no cover, table of contents or book page
#'   number is added to it.
#'
#' The study's reports are read once, and their titles read from each
#' report's page and tokens without resolving its content (a report whose
#' page depends on its template's arguments is resolved, once): the work
#' grows with the number of reports, never its square.
#'
#' @param spec The study: its folder (the one with study.yml), or the study
#'   read with [tfl_read_study_spec()].
#' @param rtf_dir A folder of RTF files (a run's output folder), or a
#'   character vector of RTF files.
#' @param set `NULL` (default): every report.  A report set's name: only the
#'   reports whose TOC entry lists it in `sets:`.  A set that no report is
#'   in is an error.
#' @param output_file The combined RTF file to write: a single path, in a
#'   folder that exists.  `NULL` (default): nothing is written; the result
#'   lists the reports (`rows`).
#' @param overwrite `TRUE` or `FALSE`: whether an existing `output_file` may
#'   be written over.
#' @param output_ids `NULL` (default): the reports in the order of their
#'   numbers.  A
#'   character vector of report ids: only those reports, in this order.  An
#'   id given twice is an error.
#' @param cover `NULL` (default): no cover page.  A cover page:
#'   `list(title = , subtitle = , date = , version = )` (and `meta`, more
#'   lines), as [rtfreporter::assemble_rtf()]'s `cover`; a field left out or
#'   `""` is not printed.
#' @param toc `TRUE` (default) or `FALSE`: whether a table of contents is
#'   written.
#' @param toc_title The table of contents' title, a single string, as
#'   [rtfreporter::assemble_rtf()]'s `toc_title`.
#' @param book_page The combined file's page number, put into every
#'   `{BOOK_PAGE}` slot the reports' pages reserved, as
#'   [rtfreporter::assemble_rtf()]'s `book_page`: a single string.  Default
#'   `"Page {AUTO_PAGE} of {AUTO_TOTAL_PAGES}"` (rtfreporter's form for it:
#'   the page counted from the combined file's first page, of all its
#'   pages, a cover and the table of contents included).  `NULL` turns it
#'   off: the slots stay empty.  A report whose pages reserve no
#'   `{BOOK_PAGE}` slot is the same either way: there is nowhere to put the
#'   number (when no file has a slot, `book_page` is not passed on).
#' @return Invisibly, a list:
#'   * `file`: the path of the file written (`output_file`); `NULL` when
#'     nothing is written.
#'   * `rows`: a data frame of every report of the study, in the order of
#'     their numbers (not cut by `set` or `output_ids`): `output_id`, `number`, `title`
#'     (as printed), `toc` (the TOC line), `rtf` (its file in `rtf_dir`,
#'     `NA` when there is none) and `in_set` (`TRUE` when `set` is `NULL` or
#'     the report is in it).
#'   * `included`: a data frame of the reports in the file, in order
#'     (`output_id`, `number`, `title`, `toc`, `rtf`); `NULL` when nothing is
#'     written.
#'   * `missing`: a data frame of the reports left out for want of an RTF
#'     (`output_id`, `number`, `title`), no rows when none is; `NULL` when
#'     nothing is written.
#' @examples
#' # a fictional study of three reports; the RTFs of two of them
#' d <- file.path(tempfile(), "study")
#' dir.create(file.path(d, "spec", "outputs"), recursive = TRUE)
#' writeLines(c("spec_version: 3", "study_id: STUDY-X",
#'              "settings: {file: '{output_id}.rtf'}"), file.path(d, "study.yml"))
#' writeLines(c("outputs:",
#'              "  - {id: T-14-1-1, kind: table, sets: [Topline]}",
#'              "  - {id: T-14-2-1, kind: table}",
#'              "  - {id: T-14-3-1, kind: table, sets: [Topline]}"),
#'            file.path(d, "spec", "toc.yml"))
#' # its copy of the series' page (the header prints each report's label)
#' ser <- file.path(d, "spec", "series", "tflspec_v1")
#' dir.create(file.path(ser, "templates"), recursive = TRUE)
#' invisible(file.copy(file.path(tfl_series_dir("tflspec_v1"), "series.yml"), ser))
#' invisible(file.copy(file.path(tfl_series_dir("tflspec_v1"), "templates", "page_standard.yml"),
#'                     file.path(ser, "templates")))
#' titles <- c("T-14-1-1" = "Demographics", "T-14-2-1" = "Disposition",
#'             "T-14-3-1" = "Adverse Events")
#' for (id in names(titles)) {
#'   writeLines(c(paste0("id: ", id), "kind: table", paste0("label: ", titles[[id]]),
#'                "template: {name: tflspec_v1/page_standard}",
#'                "tokens: {OUTPUT_POPULATION: Safety Population}"),
#'              file.path(d, "spec", "outputs", paste0(id, ".yml")))
#' }
#' rtf <- file.path(tempdir(), "run-output")
#' dir.create(rtf, showWarnings = FALSE)
#' for (id in c("T-14-1-1", "T-14-3-1")) {
#'   doc <- rtfreporter::rtf_document() |>
#'     rtfreporter::rtf_tables(data.frame(Parameter = "Age", Value = "51.0")) |>
#'     rtfreporter::rtf_titles(list(c(id, titles[[id]])))
#'   rtfreporter::generate_rtfreport(doc, file.path(rtf, paste0(id, ".rtf")),
#'                                   overwrite = TRUE)
#' }
#' # the reports to choose from (nothing written)
#' tfl_combine_rtf(d, rtf)$rows[c("output_id", "toc", "rtf")]
#' out <- tempfile(fileext = ".rtf")
#' res <- tfl_combine_rtf(d, rtf, output_file = out)
#' res$included[c("output_id", "toc")]
#' res$missing
#' # one report set only
#' res <- tfl_combine_rtf(d, rtf, set = "Topline", output_file = out, overwrite = TRUE)
#' res$included$output_id
#' # the reports chosen, in the order chosen, with a cover and no TOC
#' res <- tfl_combine_rtf(d, rtf, output_file = out, overwrite = TRUE,
#'                        output_ids = c("T-14-3-1", "T-14-1-1"),
#'                        cover = list(title = "Study STUDY-X", subtitle = "Topline Results",
#'                                     date = "2027-01-08", version = "Draft 1"),
#'                        toc = FALSE)
#' res$included$output_id
#' unlink(c(dirname(d), rtf, out), recursive = TRUE)
#' @seealso [tfl_report_path()], [rtfreporter::assemble_rtf()]
#' @export
tfl_combine_rtf <- function(spec, rtf_dir, set = NULL, output_file = NULL, overwrite = FALSE,
                            output_ids = NULL, cover = NULL, toc = TRUE,
                            toc_title = "Table of Contents",
                            book_page = "Page {AUTO_PAGE} of {AUTO_TOTAL_PAGES}") {
  fn <- "tfl_combine_rtf()"
  one_string <- function(x) is.character(x) && length(x) == 1L && !is.na(x)
  if (!is.null(output_file) && (!one_string(output_file) || !nzchar(output_file))) {
    .ard_stop(fn, ": `output_file` is the combined RTF's path, a single string ",
              "(NULL: nothing written, the reports listed).")
  }
  if (!is.logical(overwrite) || length(overwrite) != 1L || is.na(overwrite)) {
    .ard_stop(fn, ": `overwrite` is TRUE or FALSE.")
  }
  if (!is.null(set) && (!one_string(set) || !nzchar(set))) {
    .ard_stop(fn, ": `set` is a report set's name, a single string (NULL: every report).")
  }
  if (!is.null(output_ids) && (!is.character(output_ids) || !length(output_ids) ||
                               anyNA(output_ids) || !all(nzchar(output_ids)))) {
    .ard_stop(fn, ": `output_ids` is the ids of the reports to combine, a character ",
              "vector (NULL: every report, in the order of their numbers).")
  }
  if (anyDuplicated(output_ids)) {
    .ard_stop(fn, ": `output_ids` gives ", paste(unique(output_ids[duplicated(output_ids)]),
                                                 collapse = ", "), " more than once.")
  }
  .combine_rtf_check_opts(cover, toc, toc_title, book_page, fn)
  # (the study's reports read once for the whole call: R/outputs_once.R)
  if (.outputs_once_open()) on.exit(.outputs_once_close(), add = TRUE)
  if (is.character(spec) && length(spec) == 1L) spec <- tfl_read_study_spec(spec)
  if (!inherits(spec, "tfl_study_spec")) {
    .ard_stop(fn, ": `spec` is a study read with tfl_read_study_spec(), or its folder.")
  }
  rtf <- .combine_rtf_files(rtf_dir, fn)
  rows <- .combine_rtf_rows(spec, set, fn)
  # each report's RTF: the file its program writes, by name (case aside,
  # as Windows names it)
  rows$rtf <- unname(rtf[match(tolower(rows$file), tolower(basename(rtf)))])
  unknown <- setdiff(output_ids, rows$output_id)
  if (length(unknown)) {
    .ard_stop(fn, ": `output_ids` names ", length(unknown), " id(s) that are not reports of ",
              "the study: ", paste(unknown, collapse = ", "), ".")
  }
  listed <- rows[c("output_id", "number", "title", "toc", "rtf", "in_set")]
  rownames(listed) <- NULL
  if (is.null(output_file)) {
    return(invisible(list(file = NULL, rows = listed, included = NULL, missing = NULL)))
  }

  # the reports to combine: the set's (or all), in output_ids' order and
  # only those when it is given
  sel <- rows[rows$in_set, , drop = FALSE]
  if (!is.null(output_ids)) {
    sel <- sel[match(intersect(output_ids, sel$output_id), sel$output_id), , drop = FALSE]
    if (!nrow(sel)) {
      .ard_stop(fn, ": none of `output_ids` (", paste(output_ids, collapse = ", "),
                ") is in set ", set, ".")
    }
  }
  have <- !is.na(sel$rtf)
  cols <- c("output_id", "number", "title")
  missing <- sel[!have, cols, drop = FALSE]
  included <- sel[have, c(cols, "toc", "rtf"), drop = FALSE]
  rownames(missing) <- NULL
  rownames(included) <- NULL
  if (!is.null(output_ids) && nrow(missing)) {
    .ard_stop(fn, ": ", nrow(missing), " report(s) of `output_ids` with no RTF in `rtf_dir`: ",
              paste(sprintf("%s (%s)", missing$output_id, sel$file[!have]), collapse = ", "),
              ".")
  }
  if (!nrow(included)) {
    .ard_stop(fn, ": none of the ", nrow(sel), " report(s)",
              if (!is.null(set)) paste0(" of set ", set), " has an RTF in `rtf_dir` (",
              paste(sel$file, collapse = ", "), ").")
  }
  if (nrow(missing)) {
    message(sprintf("%s: %d report(s) with no RTF left out: %s.", fn, nrow(missing),
                    paste(missing$output_id, collapse = ", ")))
  }
  if (nrow(included) == 1L) {
    # (rtfreporter::assemble_rtf() combines two files or more: one is the
    # file itself)
    if (file.exists(output_file) && !isTRUE(overwrite)) {
      .ard_stop(fn, ": `output_file` already exists. Set overwrite = TRUE.")
    }
    if (!file.copy(included$rtf, output_file, overwrite = TRUE)) {
      .ard_stop(fn, ": the RTF could not be copied to ", output_file, ".")
    }
    message(sprintf(paste0("%s: one report has an RTF (%s): copied as it is, with no cover, ",
                           "table of contents or book page number."),
                    fn, included$output_id))
  } else {
    # (the book page only when a file has a slot for it: filling none costs
    # the whole file's lines, for nothing)
    if (!is.null(book_page) && !any(vapply(included$rtf, .rtf_has_book_page_slot, NA))) {
      book_page <- NULL
    }
    rtfreporter::assemble_rtf(included$rtf, output_file, overwrite = overwrite,
                              cover = cover, toc = if (isTRUE(toc)) included$toc,
                              toc_title = toc_title, book_page = book_page)
  }
  invisible(list(file = output_file, rows = listed, included = included, missing = missing))
}

# Does an RTF file reserve a {BOOK_PAGE} slot?  rtfreporter writes the slot
# as the ignorable destination `{\*\rtfreporterbookpage}` (its
# rtf_commands.R, fields$book_page_slot) and assemble_rtf() fills that text
# where it is found; the same text is looked for here.
.rtf_has_book_page_slot <- function(file) {
  n <- file.size(file)
  if (is.na(n) || !n) return(FALSE)
  txt <- readChar(file, n, useBytes = TRUE)
  grepl("{\\*\\rtfreporterbookpage}", txt, fixed = TRUE, useBytes = TRUE)
}

# The options passed on to rtfreporter::assemble_rtf(), checked here too so
# that the one-RTF copy (which does not call it) refuses the same values
.combine_rtf_check_opts <- function(cover, toc, toc_title, book_page, fn) {
  one_string <- function(x) is.character(x) && length(x) == 1L && !is.na(x)
  if (!is.logical(toc) || length(toc) != 1L || is.na(toc)) {
    .ard_stop(fn, ": `toc` is TRUE or FALSE.")
  }
  if (!one_string(toc_title)) .ard_stop(fn, ": `toc_title` is a single string.")
  if (!is.null(book_page) && !one_string(book_page)) {
    .ard_stop(fn, ": `book_page` is NULL or a single string.")
  }
  fields <- c("title", "subtitle", "date", "version", "meta")
  if (!is.null(cover) && (!is.list(cover) || is.data.frame(cover) ||
                          (length(cover) && (is.null(names(cover)) ||
                                             !all(names(cover) %in% fields))))) {
    .ard_stop(fn, ": `cover` is NULL or a list of title, subtitle, date and version ",
              "(and meta).")
  }
  invisible(NULL)
}

# The RTF files: a folder's (its .rtf files) or the files given
.combine_rtf_files <- function(rtf_dir, fn) {
  if (!is.character(rtf_dir) || !length(rtf_dir) || anyNA(rtf_dir)) {
    .ard_stop(fn, ": `rtf_dir` is a folder of RTF files, or the RTF files.")
  }
  if (length(rtf_dir) == 1L && dir.exists(rtf_dir)) {
    return(list.files(rtf_dir, "[.]rtf$", ignore.case = TRUE, full.names = TRUE))
  }
  rtf_dir[file.exists(rtf_dir) & !dir.exists(rtf_dir)]
}

# Every report of the study, in the order of their numbers
# (.combine_order()): a data frame of output_id, number, title, toc (the TOC line),
# file (the RTF's name its program writes) and in_set (in `set`, or TRUE
# when `set` is NULL)
.combine_rtf_rows <- function(study, set, fn) {
  outs <- if (!is.null(study$dir)) tfl_read_outputs(study$dir) else list()
  toc <- study$toc$outputs %||% list()
  toc_ids <- vapply(toc, function(e) .na_scalar(e$id), "")
  ids <- names(outs)
  if (!length(ids)) .ard_stop(fn, ": the study has no report.")
  in_set <- rep(TRUE, length(ids))
  if (!is.null(set)) {
    set_ids <- toc_ids[vapply(toc, function(e) set %in% as.character(unlist(e$sets)), NA)]
    in_set <- ids %in% set_ids
    if (!any(in_set)) {
      sets <- unique(unlist(lapply(toc, function(e) as.character(unlist(e$sets)))))
      .ard_stop(fn, ": no report of the study is in set ", set, " (the TOC's sets: ",
                if (length(sets)) paste(sets, collapse = ", ") else "none", ").")
    }
  }
  # (each template's chain resolved once for the listing, R/call_once.R)
  if (.call_once_open()) on.exit(.call_once_close(), add = TRUE)
  rows <- do.call(rbind, lapply(ids, function(id) .combine_rtf_row(outs[[id]], study)))
  rows$in_set <- in_set
  rows <- rows[.combine_order(rows$number, rows$output_id), , drop = FALSE]
  rownames(rows) <- NULL
  rows
}

# The combine's order (tflplanner spec 5-7-2): by the reports' numbers
# ("Table 14.1.1"; the id when a report has none), a natural sort: the runs
# of digits compared as numbers ("Table 14.1.2" before "Table 14.1.10"),
# the rest as plain strings, the same in every locale ("Figure" before
# "Listing" before "Table").  The id breaks a tie.  An index vector.
.combine_order <- function(number, id) {
  key <- ifelse(is.na(number) | !nzchar(trimws(number)), id, number)
  # (each run of digits, its leading zeros dropped, left-padded with zeros
  # to one width: compared as strings they compare as numbers)
  nat <- vapply(key, function(k) {
    runs <- regmatches(k, gregexpr("[0-9]+|[^0-9]+", k))[[1L]]
    dig <- grepl("^[0-9]", runs)
    d <- sub("^0+(?=[0-9])", "", runs[dig], perl = TRUE)
    runs[dig] <- paste0(strrep("0", pmax(0L, 30L - nchar(d))), d)
    paste(runs, collapse = "")
  }, "", USE.NAMES = FALSE)
  order(nat, id, method = "radix")
}

# One report's row: its number and printed title, its TOC line and file
.combine_rtf_row <- function(o, study) {
  ro <- .report_for_titles(o, study)
  pt <- .report_printed_titles(ro %||% o, study, resolved = !is.null(ro))
  title <- paste(pt$titles[pt$titles != pt$number], collapse = " ")
  if (!nzchar(title) && is.character(o$label) && length(o$label) == 1L && !is.na(o$label)) {
    title <- o$label
  }
  data.frame(output_id = o$id, number = pt$number, title = title,
             toc = trimws(paste(pt$number, title)),
             file = basename(.output_rtf_path(o, study)), stringsAsFactors = FALSE)
}

# A report's number and the titles it prints, as the AI check of the titles
# (tflplanner's K05, .ai_printed_titles()) reads them: where the page's
# header or titles print the report's own tokens ({OUTPUT_LABEL},
# {OUTPUT_TITLE}, {OUTPUT_POPULATION}, .page_output_tokens_used()), those
# lines, then the page's own `titles` lines; else the page's `titles` lines.
# Each line as printed: its tokens filled (the header's "({OUTPUT_POPULATION})"
# is "(Safety Population)"), a line whose token is empty left out as
# rtfreporter leaves it out, a line given twice kept once.  `number`: the
# report's {OUTPUT_LABEL} ("Table 14.1.1"), its own token's value when it
# gives one.  `ro` resolved (`resolved = TRUE`), or as read when it cannot be.
.report_printed_titles <- function(ro, study, resolved = TRUE) {
  tk <- if (resolved) tryCatch(.output_tokens(ro, study), error = function(e) character()) else character()
  id <- ro$id %||% NA_character_
  number <- unname(tk["OUTPUT_LABEL"])
  if (!length(number) || is.na(number) || !nzchar(number)) {
    words <- .ard_spec_kind_words
    for (k in names(words)) {
      w <- tk[paste0("OUTPUT_KIND_", toupper(k))]
      if (length(w) && !is.na(w) && nzchar(w)) words[[k]] <- unname(w)
    }
    number <- .ard_spec_output_label(id, ro$kind %||% NA, words)
    tk[["OUTPUT_LABEL"]] <- number
  }
  # a line's text as printed; NA when a token in it is empty (one the
  # report does not give stays as written)
  fill <- function(s) {
    used <- unique(unlist(regmatches(s, gregexpr("(?<=\\{)[A-Z][A-Z0-9_]*(?=\\})", s, perl = TRUE))))
    for (k in intersect(used, names(tk))) {
      v <- tk[[k]]
      if (is.na(v) || !nzchar(v)) return(NA_character_)
      s <- gsub(paste0("{", k, "}"), v, s, fixed = TRUE)
    }
    trimws(s)
  }
  pg <- ro$page %||% list()
  mine <- .page_output_tokens_used(pg)
  # (the header's cells that print the report's own tokens, in order)
  hd <- as.character(unlist(.page_args(pg$header)))
  pat <- paste0("\\{(", paste(mine, collapse = "|"), ")\\}")
  hd <- if (length(mine)) hd[!is.na(hd) & grepl(pat, hd)] else character()
  own <- vapply(.page_args(pg$titles), function(l) {
    x <- unlist(l[intersect(c("left", "center", "right"), names(l))])
    trimws(paste(x[!is.na(x) & nzchar(x)], collapse = " "))
  }, "")
  lines <- vapply(c(hd, unname(own)), fill, "", USE.NAMES = FALSE)
  lines <- unique(lines[!is.na(lines) & nzchar(lines)])
  list(number = number, titles = lines)
}

# A report as its printed titles read it (.report_printed_titles()): the
# light path, its page and tokens without its content folded
# (.report_light()), else tfl_resolve_output(); NULL when it cannot be
# resolved (tflspec#1368: listing 200 reports).
.report_for_titles <- function(o, study) {
  lo <- tryCatch(.report_light(o, study), error = function(e) NULL)
  if (!is.null(lo)) return(lo)
  tryCatch(suppressMessages(tfl_resolve_output(o, study)), error = function(e) NULL)
}

# A report's page and tokens as tfl_resolve_output() gives them, without
# folding its content (tflspec#1368): its template's chain resolved in the
# study's copy of the series (once in a pass of R/call_once.R: a listing
# opens one, each template's chain read once), its own page over the
# chain's, its label and its tokens resolved as the fold resolves them, its
# analysis set read from the report as written (.report_set(): its template's
# argument).  Only for a report whose titles cannot depend on more of its
# content or arguments than that: a series template's, no `{argument}` in the
# label, header or titles, its set told by .report_light_set() when they print
# it, no page value (.report_light_paged()).  NULL for any other (the caller
# resolves it).  Its other parts -- the footnotes, a figure's size -- may still
# say an `{argument}`: a reader of titles alone takes it.
.report_light <- function(o, study) {
  if (!inherits(o, "tfl_output") || isTRUE(attr(o, "resolved"))) return(NULL)
  ts <- .tpl_spec_of(o)
  if (is.null(ts) || !.tpl_is_file_name(ts$name) || .light_says_args(o)) return(NULL)
  name <- .tpl_name_in(ts$name, "tfl_resolve_output()")
  ch <- .once("titles_chain", list(name, study, .call_once_options()),
              function() .report_light_chain(name, study))
  if (isFALSE(ch)) return(NULL)
  r <- .series_resolve(list(page = o$page, label = o$label, tokens = o$tokens, args = ts$args),
                       ch$series, ch$study, name, origin = "report")
  lo <- structure(list(id = o$id, kind = o$kind, label = r$label, template = o$template,
                       data = o$data, ard = o$ard, content = o$content, tokens = r$tokens,
                       page = .report_fold_page(.page_over(ch$tpl$page %||% list(), r$page))),
                  class = class(o))
  if ("OUTPUT_POPULATION" %in% .page_output_tokens_used(lo$page) &&
      !.report_light_set(o, ts, ch$tpl, study)) return(NULL)
  lo <- .tokens_resolve(lo, study)
  if (.report_light_paged(lo, r$args, ch$tpl, study)) return(NULL)
  attr(lo, "resolved") <- TRUE
  lo
}

# A series template's chain as .report_light() reads it: list(tpl, series,
# study), or FALSE when its label, header or titles say an `{argument}` or it
# cannot be read
.report_light_chain <- function(name, study) {
  tryCatch({
    st <- .tr_study_of(study)
    def <- .tpl_def(name, attr(st, "study_dir"))
    sr <- .tr_series(name, attr(def, "file"), attr(st, "study_dir"), "tfl_resolve_output()")
    tpl <- .series_resolve(def, sr, st, name)
    if (.light_says_args(tpl)) FALSE else list(tpl = tpl, series = sr, study = st)
  }, error = function(e) FALSE)
}

# Does the label, header or titles of `x` (a report or a template's chain) say
# an `{argument}`?  A page that is one value, not a map, may be anything
.light_says_args <- function(x) {
  pg <- x$page
  txt <- as.character(unlist(list(x$label, if (is.list(pg)) pg[c("header", "titles")] else pg)))
  any(grepl("\\{[a-z_][A-Za-z0-9_.]*\\}", txt))
}

# Can .report_set() tell the set of the report `o` as written (`ts`, its
# template and arguments) as its data rows tell it once folded?  A template of
# no rows: the report's own rows are all there are.  Else each of the
# template's rows that carries a set takes it from its set argument, whatever
# a `when:` says, and neither a row of the report's nor an unset argument
# changes them.  (The set written twice stops, as the fold does.)
.report_light_set <- function(o, ts, tpl, study) {
  rows <- tpl$data
  if (!length(rows)) return(TRUE)
  sp <- .tpl_set_param(ts$name, study$dir)
  if (is.na(sp) || !is.null(names(rows)) || length(.data_rows(o)) ||
      inherits(ts$args[[sp]], "tfl_unset")) return(FALSE)
  .tpl_set_fill(ts$args, sp, o, o$id)
  carry <- Filter(.set_row_carries, rows)
  length(carry) > 0L && all(vapply(carry, function(a) {
    is.null(a[["when"]]) && identical(.na_scalar(unlist(a[["population"]])), paste0("{", sp, "}"))
  }, NA))
}

# May a token the titles print be a column the report pages on
# (.report_page_value_cols()), which takes no value of the series' default?
# The columns are known only once the content is folded: any text of the
# report's arguments and content or of the template's params and content
# that is the token's name says it may
.report_light_paged <- function(lo, args, tpl, study) {
  took <- setdiff(names(.page_args(study$series_tokens)),
                  c(names(.study_tokens(study)), attr(lo, "tokens_own")))
  took <- intersect(took, .page_tokens_printed(lo$page))
  said <- unlist(list(args, lo$content, tpl$params, tpl$derive, tpl$content), use.names = FALSE)
  length(took) > 0L && any(vapply(took, function(k) {
    any(grepl(paste0("\\b", k, "\\b"), as.character(said)))
  }, NA))
}
