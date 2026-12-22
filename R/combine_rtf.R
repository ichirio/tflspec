# The SPEC's part of combining a run's reports into one RTF (tflplanner spec
# 5-7): which reports, in what order, with what TOC line, and the RTF file
# each one's program writes.  Reading the RTFs and writing the combined
# file is tflplanner's (combine_batch()), as are the runs.

#' A study's reports as a combined RTF lists them
#'
#' `tfl_combine_rows()` gives the SPEC's part of combining a study's report
#' RTFs into one file: every report, in the order of the combined file and
#' its table of contents, with its TOC line and the name of the RTF its
#' program writes.  It reads no RTF and writes nothing: tflplanner
#' (`combine_batch()`) picks the run, matches the files and writes the
#' combined RTF with [rtfreporter::assemble_rtf()].
#'
#' * **The order:** by the reports' numbers (`"Table 14.1.1"`), the
#'   numbers' digits read as numbers: `"Table 14.1.2"` before
#'   `"Table 14.1.10"`, otherwise in plain string order (`"Figure"` before
#'   `"Listing"` before `"Table"`); a report with no number by its id.
#' * **The TOC line:** the report's number (its `{OUTPUT_LABEL}`), a space
#'   and its title as printed: the lines of the page's header or titles that
#'   print the report's own tokens (`{OUTPUT_TITLE}`, `{OUTPUT_POPULATION}`),
#'   their tokens filled, then the page's own `titles` lines, joined with a
#'   space.  A line that is the number itself, or whose token the report
#'   leaves empty, is left out.
#' * **The file:** the RTF's file name the report's program writes
#'   ([tfl_report_path()]'s file name).
#'
#' The study's reports are read once, and their titles read from each
#' report's page and tokens without resolving its content (a report whose
#' page depends on its template's arguments is resolved, once).
#'
#' @param spec The study: its folder (the one with study.yml), or the study
#'   read with [tfl_read_study_spec()].
#' @param set `NULL` (default): every report is in the set.  A report set's
#'   name: `in_set` is `TRUE` for the reports whose TOC entry lists it in
#'   `sets:`; a set no report is in is an error.
#' @return A data frame, one row a report of the study, in the combined
#'   file's order: `output_id`, `number`, `title` (as printed), `toc` (the
#'   TOC line), `file` (the RTF's file name) and `in_set`.
#' @examples
#' d <- file.path(tempfile(), "study")
#' dir.create(file.path(d, "spec", "outputs"), recursive = TRUE)
#' writeLines(c("spec_version: 3", "study_id: STUDY-X",
#'              "settings: {file: '{output_id}.rtf'}"), file.path(d, "study.yml"))
#' writeLines(c("outputs:",
#'              "  - {id: T-14-2-1, kind: table, sets: [Topline]}",
#'              "  - {id: T-14-1-1, kind: table}"),
#'            file.path(d, "spec", "toc.yml"))
#' # its copy of the series' page (the header prints each report's label)
#' ser <- file.path(d, "spec", "series", "tflspec_v1")
#' dir.create(file.path(ser, "templates"), recursive = TRUE)
#' invisible(file.copy(file.path(tfl_series_dir("tflspec_v1"), "series.yml"), ser))
#' invisible(file.copy(file.path(tfl_series_dir("tflspec_v1"), "templates", "page_standard.yml"),
#'                     file.path(ser, "templates")))
#' titles <- c("T-14-1-1" = "Demographics", "T-14-2-1" = "Disposition")
#' for (id in names(titles)) {
#'   writeLines(c(paste0("id: ", id), "kind: table", paste0("label: ", titles[[id]]),
#'                "template: {name: tflspec_v1/page_standard}",
#'                "tokens: {OUTPUT_POPULATION: Safety Population}"),
#'              file.path(d, "spec", "outputs", paste0(id, ".yml")))
#' }
#' tfl_combine_rows(d, set = "Topline")
#' unlink(dirname(d), recursive = TRUE)
#' @seealso [tfl_report_path()], [rtfreporter::assemble_rtf()]
#' @export
tfl_combine_rows <- function(spec, set = NULL) {
  fn <- "tfl_combine_rows()"
  if (!is.null(set) && (!is.character(set) || length(set) != 1L || is.na(set) || !nzchar(set))) {
    .ard_stop(fn, ": `set` is a report set's name, a single string (NULL: every report).")
  }
  # (the study's reports read once for the whole call: R/outputs_once.R)
  if (.outputs_once_open()) on.exit(.outputs_once_close(), add = TRUE)
  if (is.character(spec) && length(spec) == 1L) spec <- tfl_read_study_spec(spec)
  if (!inherits(spec, "tfl_study_spec")) {
    .ard_stop(fn, ": `spec` is a study read with tfl_read_study_spec(), or its folder.")
  }
  .combine_rtf_rows(spec, set, fn)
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
# chain's, its label, its data rows and its tokens resolved as the fold
# resolves them.  Only for a report whose page and tokens cannot depend on
# its content or its template's arguments: a series template's report that
# gives the template no argument, the chain with no data rows, no analysis
# and no `{argument}` in its page or label.  NULL for any other (the caller
# resolves it).
.report_light <- function(o, study) {
  if (!inherits(o, "tfl_output") || isTRUE(attr(o, "resolved"))) return(NULL)
  ts <- .tpl_spec_of(o)
  if (is.null(ts) || !.tpl_is_file_name(ts$name) || length(ts$args)) return(NULL)
  name <- .tpl_name_in(ts$name, "tfl_resolve_output()")
  ch <- .once("titles_chain", list(name, study, .call_once_options()),
              function() .report_light_chain(name, study))
  if (isFALSE(ch)) return(NULL)
  r <- .series_resolve(list(page = o$page, label = o$label, tokens = o$tokens), ch$series,
                       ch$study, name, origin = "report")
  lo <- structure(list(id = o$id, kind = o$kind, label = r$label %||% ch$tpl$label,
                       data = o$data, ard = o$ard, content = o$content, tokens = r$tokens,
                       page = .report_fold_page(.page_over(ch$tpl$page %||% list(), r$page))),
                  class = class(o))
  lo <- .tokens_resolve(lo, study)
  attr(lo, "resolved") <- TRUE
  lo
}

# A series template's chain as .report_light() reads it: list(tpl, series,
# study), or FALSE when its page or label can depend on the report (it has
# data rows, analysis rows or an `{argument}` in its page or label) or it
# cannot be read
.report_light_chain <- function(name, study) {
  tryCatch({
    st <- .tr_study_of(study)
    def <- .tpl_def(name, attr(st, "study_dir"))
    sr <- .tr_series(name, attr(def, "file"), attr(st, "study_dir"), "tfl_resolve_output()")
    tpl <- .series_resolve(def, sr, st, name)
    txt <- as.character(unlist(c(tpl$page, tpl$label)))
    if (length(tpl$data) || length(tpl$analysis) ||
        any(grepl("\\{[a-z_][A-Za-z0-9_.]*\\}", txt))) FALSE else
      list(tpl = tpl, series = sr, study = st)
  }, error = function(e) FALSE)
}
