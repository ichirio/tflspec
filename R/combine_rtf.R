# A run's reports combined into one RTF with a table of contents
# (tflspec#1360, tflplanner spec 5-7-5).  The SPEC's part only: which
# reports, in what order, with what TOC line, and which RTF is each one's.
# Runs and their records are tflplanner's (PRINCIPLES 1.43): no home is read
# and no run is picked here; the caller gives the folder (or files) of RTFs.

#' Combine a study's report RTFs into one RTF with a table of contents
#'
#' `tfl_combine_rtf()` puts the RTF files of a study's reports into one RTF
#' file, a table of contents first, with [rtfreporter::assemble_rtf()].  It
#' is the SPEC's part of combining a run's reports: the caller (tflplanner)
#' picks the run and gives its folder of RTFs and the output file.
#'
#' * **The reports and their order:** the study's reports in the order of
#'   its TOC (`spec/toc.yml`), then any report the TOC does not list.  With
#'   `set`, only the reports whose TOC entry names that report set
#'   (`sets:`).
#' * **Each report's RTF:** the file whose name is the one the report's
#'   program writes ([tfl_report_path()]'s file name), in `rtf_dir`.
#' * **The TOC lines:** the report's number (`"Table 14.1.1"`, its
#'   `{OUTPUT_LABEL}`), a space and its title as printed: the lines of the
#'   page's header or titles that print the report's own tokens
#'   (`{OUTPUT_TITLE}`, `{OUTPUT_POPULATION}`; the series' header prints
#'   them), their tokens filled, then the page's own `titles` lines; the
#'   lines joined with a space.  The lines are those the check of the
#'   printed titles reads (tflplanner's K05); a line that is the number
#'   itself, or whose token the report leaves empty, is left out.
#' * **A report with no RTF** is left out of the file.  It is in the
#'   result's `missing`, and one message lists them all.  When no report has
#'   an RTF, it stops.  [rtfreporter::assemble_rtf()] combines two files or
#'   more: when only one report has an RTF, that file is copied to
#'   `output_file` as it is (no table of contents), with a message.
#'
#' The study's reports are read once and each report resolved once: the
#' work grows with the number of reports, never its square.
#'
#' @param spec The study: its folder (the one with study.yml), or the study
#'   read with [tfl_read_study_spec()].
#' @param rtf_dir A folder of RTF files (a run's output folder), or a
#'   character vector of RTF files.
#' @param set `NULL` (default): every report.  A report set's name: only the
#'   reports whose TOC entry lists it in `sets:`.
#' @param output_file The combined RTF file to write: a single path, in a
#'   folder that exists.
#' @param overwrite `TRUE` or `FALSE`: whether an existing `output_file` may
#'   be written over.
#' @return Invisibly, a list: `file`, the path of the file written
#'   (`output_file`); `included`, a data frame of the reports in it, in
#'   order (`output_id`, `number`, `title`, `toc`, the TOC line, and
#'   `rtf`, the file); `missing`, a data frame of the reports with no RTF
#'   (`output_id`, `number`, `title`), no rows when none is.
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
#' out <- tempfile(fileext = ".rtf")
#' res <- tfl_combine_rtf(d, rtf, output_file = out)
#' res$included[c("output_id", "toc")]
#' res$missing
#' # one report set only
#' res <- tfl_combine_rtf(d, rtf, set = "Topline", output_file = out, overwrite = TRUE)
#' res$included$output_id
#' unlink(c(dirname(d), rtf, out), recursive = TRUE)
#' @seealso [tfl_report_path()], [rtfreporter::assemble_rtf()]
#' @export
tfl_combine_rtf <- function(spec, rtf_dir, set = NULL, output_file, overwrite = FALSE) {
  fn <- "tfl_combine_rtf()"
  if (missing(output_file) || !is.character(output_file) || length(output_file) != 1L ||
      is.na(output_file) || !nzchar(output_file)) {
    .ard_stop(fn, ": `output_file` is the combined RTF's path, a single string.")
  }
  if (!is.logical(overwrite) || length(overwrite) != 1L || is.na(overwrite)) {
    .ard_stop(fn, ": `overwrite` is TRUE or FALSE.")
  }
  if (!is.null(set) && (!is.character(set) || length(set) != 1L || is.na(set) || !nzchar(set))) {
    .ard_stop(fn, ": `set` is a report set's name, a single string (NULL: every report).")
  }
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
  have <- !is.na(rows$rtf)
  cols <- c("output_id", "number", "title")
  missing <- rows[!have, cols, drop = FALSE]
  included <- rows[have, c(cols, "toc", "rtf"), drop = FALSE]
  rownames(missing) <- NULL
  rownames(included) <- NULL
  if (!nrow(included)) {
    .ard_stop(fn, ": none of the ", nrow(rows), " report(s)",
              if (!is.null(set)) paste0(" of set ", set), " has an RTF in `rtf_dir` (",
              paste(rows$file, collapse = ", "), ").")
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
    message(sprintf("%s: one report has an RTF (%s): copied as it is, with no table of contents.",
                    fn, included$output_id))
  } else {
    rtfreporter::assemble_rtf(included$rtf, output_file, overwrite = overwrite,
                              toc = included$toc)
  }
  invisible(list(file = output_file, included = included, missing = missing))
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

# The reports to combine, in the TOC's order (then those the TOC does not
# list), `set`'s only: a data frame of output_id, number, title, toc (the
# TOC line) and file (the RTF's name its program writes)
.combine_rtf_rows <- function(study, set, fn) {
  outs <- if (!is.null(study$dir)) tfl_read_outputs(study$dir) else list()
  toc <- study$toc$outputs %||% list()
  toc_ids <- vapply(toc, function(e) .na_scalar(e$id), "")
  ids <- names(outs)
  ids <- ids[order(match(ids, toc_ids, nomatch = length(toc_ids) + 1L), seq_along(ids))]
  if (!is.null(set)) {
    in_set <- toc_ids[vapply(toc, function(e) set %in% as.character(unlist(e$sets)), NA)]
    ids <- ids[ids %in% in_set]
    if (!length(ids)) {
      sets <- unique(unlist(lapply(toc, function(e) as.character(unlist(e$sets)))))
      .ard_stop(fn, ": no report of the study is in set ", set, " (the TOC's sets: ",
                if (length(sets)) paste(sets, collapse = ", ") else "none", ").")
    }
  }
  if (!length(ids)) .ard_stop(fn, ": the study has no report.")
  rows <- lapply(ids, function(id) .combine_rtf_row(outs[[id]], study))
  do.call(rbind, rows)
}

# One report's row: its number and printed title, its TOC line and file
.combine_rtf_row <- function(o, study) {
  ro <- tryCatch(suppressMessages(tfl_resolve_output(o, study)), error = function(e) NULL)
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

#' A report's printed titles
#'
#' The titles one report of a study prints, for tflplanner: its AI check of
#' the printed titles (K05) and the combined RTF's table of contents
#' ([tfl_combine_rtf()]) read the same lines.  Used by tflplanner; not part
#' of the user API.
#'
#' * `fill = TRUE`: the lines as printed, as [tfl_combine_rtf()]'s TOC line
#'   reads them: the lines of the page's header or titles that print the
#'   report's own tokens (`{OUTPUT_LABEL}`, `{OUTPUT_TITLE}`,
#'   `{OUTPUT_POPULATION}`), their tokens filled (`"(Safety Population)"`),
#'   then the page's own `titles` lines; a line whose token is empty left
#'   out, a line given twice kept once.
#' * `fill = FALSE`: the bare values of the report's own tokens the page
#'   prints (`"Safety Population"`), in the order the page names them, then
#'   the page's own `titles` lines; none when the page prints none of the
#'   report's own tokens or the report cannot be resolved.
#'
#' Whether a study's header prints the titles at all (the AI kit's
#' `titles_in_header`) is the caller's to check.
#'
#' @param spec The study: its folder (the one with study.yml), or the study
#'   read with [tfl_read_study_spec()].
#' @param output_id The report's id, a single string.
#' @param fill `TRUE` (default) or `FALSE`: the lines with their tokens
#'   filled, or the tokens' bare values.
#' @return A character vector, one element a line.
#' @keywords internal
#' @export
tfl_report_printed_titles <- function(spec, output_id, fill = TRUE) {
  fn <- "tfl_report_printed_titles()"
  if (!is.character(output_id) || length(output_id) != 1L || is.na(output_id) || !nzchar(output_id)) {
    .ard_stop(fn, ": `output_id` is a report's id, a single string.")
  }
  if (!is.logical(fill) || length(fill) != 1L || is.na(fill)) {
    .ard_stop(fn, ": `fill` is TRUE or FALSE.")
  }
  if (is.character(spec) && length(spec) == 1L) spec <- tfl_read_study_spec(spec)
  if (!inherits(spec, "tfl_study_spec")) {
    .ard_stop(fn, ": `spec` is a study read with tfl_read_study_spec(), or its folder.")
  }
  outs <- if (!is.null(spec$dir)) tfl_read_outputs(spec$dir) else list()
  o <- outs[[output_id]]
  if (is.null(o)) {
    .ard_stop(fn, ": the study has no report ", output_id, ".")
  }
  if (fill) {
    # (as tfl_combine_rtf()'s TOC line: the report as read when it cannot
    # be resolved)
    ro <- tryCatch(suppressMessages(tfl_resolve_output(o, spec)), error = function(e) NULL)
    return(.report_printed_titles(ro %||% o, spec, resolved = !is.null(ro))$titles)
  }
  ro <- tryCatch(suppressMessages(suppressWarnings(tfl_resolve_output(o, spec))),
                 error = function(e) NULL)
  if (is.null(ro)) return(character())
  pg <- ro$page %||% list()
  used <- .page_output_tokens_used(pg)
  if (!length(used)) return(character())
  tk <- tryCatch(tfl_report_tokens(ro, study = spec), error = function(e) character())
  v <- unname(as.character(tk[intersect(used, names(tk))]))
  own <- vapply(pg$titles %||% list(), function(l) {
    x <- unlist(l[intersect(c("left", "center", "right"), names(l))])
    trimws(paste(x[!is.na(x) & nzchar(x)], collapse = " "))
  }, "")
  c(v[nzchar(v)], unname(own))
}
