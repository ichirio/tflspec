# ============================================================================
#  The old names of the bundled series' templates (canon 12-14, the name
#  rows; spec 9-3-3, SR1191-SR1194).  The one map of old -> new names:
#  the readers stop on an old name (.tpl_old_name_stop(), an old form of
#  R/spec_old_forms.R), and tfl_spec_rename_templates() rewrites a study's.
#  (A rename script must leave this file and its test as they are: the old
#  names here are the point.)
# ============================================================================

# The bundled series whose names changed
.tpl_renamed_series <- "tflspec_v1"

# Its old template names -> the new ones (canon 12-14).  The A4 page
# styles are removed: a report on one uses the Letter one and says
# `page: rtf_page: {paper_size: A4}` itself (.tpl_renamed_a4).
.tpl_renamed <- c(
  standard_letter = "page_standard", small_letter = "page_small",
  standard_a4 = "page_standard", small_a4 = "page_small",
  standard_table_style = "style_table", standard_figure_style = "style_figure",
  tflspec_summary = "t_summary", tflspec_hierarchy = "t_hierarchy",
  tflspec_shift = "t_shift", tflspec_event = "t_event", tflspec_by_visit = "t_by_visit",
  tflspec_listing = "l_records", tflspec_box = "f_box", tflspec_trend = "f_trend",
  forest_hr = "f_forest_hr", km_1 = "f_km", km_simple = "f_km_fn",
  demog_baseline = "t_dm_baseline",
  tflspec_listing_summary = "t_listing_summary", tflspec_pk_conc = "t_pk_conc")

# The removed A4 page styles (their new name is the Letter one's)
.tpl_renamed_a4 <- c("standard_a4", "small_a4")

# The old bundled names among the template names `x` ("<series>/<name>",
# several as a list or joined by "+"), as written
.tpl_old_names <- function(x) {
  x <- as.character(unlist(x, use.names = FALSE))
  x <- x[!is.na(x) & grepl("/", x, fixed = TRUE)]
  x <- unlist(lapply(x, .tpl_name_parts), use.names = FALSE)
  s <- sub("/.*$", "", x)
  x[s == .tpl_renamed_series & sub("^[^/]*/", "", x) %in% names(.tpl_renamed)]
}

# The new form of the old name `old` (a bare name of .tpl_renamed)
.tpl_new_name_text <- function(old) {
  new <- paste0("`", .tpl_renamed_series, "/", .tpl_renamed[[old]], "`")
  if (old %in% .tpl_renamed_a4) {
    paste0(new, " with the report's `page: rtf_page: {paper_size: A4}` (the A4 page styles ",
           "are removed)")
  } else {
    new
  }
}

# Stop on the old bundled name `old` (a bare name of .tpl_renamed) found at
# `where`; `study_dir` the study's folder when known (the line to run names it)
.tpl_old_name_stop <- function(old, where, study_dir = NULL) {
  dir <- if (is.null(study_dir)) "<study folder>" else study_dir
  .old_form_stop("old_template_name", where,
                 was = sprintf("the old template name `%s/%s`", .tpl_renamed_series, old),
                 instead = sprintf("it is %s now; tfl_spec_rename_templates(%s) rewrites the study's old names",
                                   .tpl_new_name_text(old), q(dir)))
}

# A report's template names (`name`, as read) checked: an old bundled name stops
.tpl_old_name_check <- function(name, where, study_dir = NULL) {
  old <- .tpl_old_names(name)
  if (length(old)) .tpl_old_name_stop(sub("^[^/]*/", "", old[[1L]]), where, study_dir)
  invisible()
}

# A definition's `extends:` name `p` checked (`dir` its templates folder):
# in the bundled series an old name stops; in another series (a company's,
# made from the bundled one) an old name that is no file of its own does
.tpl_old_extends_check <- function(p, dir, where) {
  if (!p %in% names(.tpl_renamed)) return(invisible())
  own <- basename(dirname(dir)) != .tpl_renamed_series
  if (own && file.exists(file.path(dir, paste0(p, ".yml")))) return(invisible())
  .tpl_old_name_stop(p, where)
}

#' Rewrite a study's old names of the bundled templates
#'
#' The templates of the series `tflspec_v1` were renamed (`tflspec_summary`
#' is `t_summary`, `km_1` is `f_km`, `standard_letter` is `page_standard`
#' ...), and a SPEC with an old name no longer reads.  This rewrites a
#' study's old names to the new ones, in one go: its report SPECs
#' (`spec/outputs/`), its copy of the series (`spec/series/tflspec_v1/`: the
#' template files' names, their `name:` and `extends:`, and `copied.yml`'s
#' keys, source names and md5), the AI's draft report SPECs
#' (`ai/spec/outputs/`), its TOC (`spec/toc.yml`) and the `extends:` of a
#' company series copied into the study that names an old bundled template
#' it has no file of (a name the company series has a file of is its own,
#' and is left).  The study's Excel workbooks are not changed: an old name
#' in a cell is listed (its file, sheet and cell), for a hand.
#'
#' The A4 page styles (`standard_a4`, `small_a4`) are removed: a report on
#' one names `page_standard` (`page_small`) and gets `paper_size: A4` in its
#' `page: rtf_page:`.  A study's copy of an A4 style is renamed to the
#' Letter one's name when the study has no copy of that, else it is moved
#' to `spec/.backup/`.
#'
#' Running it again on the same study changes nothing (a workbook's old
#' names are listed again until they are changed).
#'
#' @param study_dir The study's folder.
#' @return A data frame, one row a name changed: `file` (relative to the
#'   study folder, as it is now), `where` (`template`, `page`, `name`,
#'   `extends`, `file name`, `copied.yml`, `removed`, or
#'   `xlsx:<sheet>!<cell>` for a workbook's cell), `old`, `new`, `note`
#'   (`"not changed"` for a workbook's cell, else `""`); invisibly.  Each
#'   file's changes are also shown as a message.  No rows when the study has
#'   no old names.
#' @examples
#' d <- tempfile()
#' dir.create(file.path(d, "spec", "outputs"), recursive = TRUE)
#' writeLines(c("id: T-1", "kind: table",
#'              "template: {name: tflspec_v1/t_summary}"),
#'            file.path(d, "spec", "outputs", "T-1.yml"))
#' tfl_spec_rename_templates(d)
#' @export
tfl_spec_rename_templates <- function(study_dir) {
  fn <- "tfl_spec_rename_templates()"
  study_dir <- .study_check_dir(study_dir, fn)
  spec <- .spec_dir(study_dir)
  out <- .rename_rows()
  # (the series first: the reports then name files that are there)
  root <- .study_series_root(study_dir)
  series <- if (dir.exists(root)) sort(list.dirs(root, full.names = FALSE, recursive = FALSE)) else character()
  for (s in series) {
    out <- rbind(out, .rename_series(file.path(root, s), study_dir, spec, bundled = s == .tpl_renamed_series))
  }
  reports <- unlist(lapply(c(file.path(spec, .study_file("outputs")), file.path(study_dir, "ai", "spec", "outputs")),
                           function(d) sort(list.files(d, "[.]ya?ml$", full.names = TRUE, recursive = TRUE))))
  for (f in reports) out <- rbind(out, .rename_report(f, study_dir))
  # (the TOC: the names the AI's requests take, as a report's)
  toc <- file.path(spec, .study_file("toc"))
  if (file.exists(toc)) out <- rbind(out, .rename_report(toc, study_dir, page = FALSE))
  out <- rbind(out, .rename_xlsx(study_dir))
  rownames(out) <- NULL
  if (!nrow(out)) {
    message(fn, ": no old template names in ", study_dir, ".")
  } else {
    for (f in unique(out$file)) {
      r <- out[out$file == f, , drop = FALSE]
      x <- startsWith(r$where, "xlsx:")
      pair <- sprintf("%s -> %s", r$old, r$new)
      pair[x] <- sprintf("%s: %s -> %s", sub("^xlsx:", "", r$where[x]), r$old[x], r$new[x])
      message(f, if (all(x)) " (not changed: change these cells by hand)", ": ", paste(pair, collapse = ", "))
    }
  }
  invisible(out)
}

# The result's rows
.rename_rows <- function(file = character(), where = character(), old = character(), new = character(),
                         note = rep("", length(file))) {
  data.frame(file = file, where = where, old = old, new = new, note = note, stringsAsFactors = FALSE)
}

# `f` relative to the study folder `study_dir`
.rename_rel <- function(f, study_dir) {
  f <- normalizePath(f, winslash = "/", mustWork = FALSE)
  if (startsWith(f, paste0(study_dir, "/"))) substring(f, nchar(study_dir) + 2L) else f
}

# A bare name `old` in text, whole (not inside a longer name or a path's tail)
.rename_re <- function(old, series = FALSE) {
  if (series) {
    sprintf("(?<![A-Za-z0-9_])%s/%s(?![A-Za-z0-9_])", .tpl_renamed_series, old)
  } else {
    sprintf("(?<![A-Za-z0-9_/])%s(?![A-Za-z0-9_])", old)
  }
}

# A file's lines written back as UTF-8
.rename_write <- function(lines, f) {
  writeLines(enc2utf8(lines), f, useBytes = TRUE)
}

# One report file (`f`; the TOC too): its `<series>/<old>` names
# rewritten, a report on a removed A4 page style given `page: rtf_page:
# {paper_size: A4}` (`page` FALSE: the TOC, whose entries hold no page)
.rename_report <- function(f, study_dir, page = TRUE) {
  lines <- .read_utf8(f)
  txt <- paste(lines, collapse = "\n")
  rows <- .rename_rows()
  a4 <- FALSE
  for (old in names(.tpl_renamed)) {
    re <- .rename_re(old, series = TRUE)
    if (!grepl(re, txt, perl = TRUE)) next
    new <- paste0(.tpl_renamed_series, "/", .tpl_renamed[[old]])
    txt <- gsub(re, new, txt, perl = TRUE)
    rows <- rbind(rows, .rename_rows("", "template", paste0(.tpl_renamed_series, "/", old), new))
    a4 <- a4 || old %in% .tpl_renamed_a4
  }
  if (!nrow(rows)) return(rows)
  lines <- strsplit(txt, "\n", fixed = TRUE)[[1L]]
  if (a4 && page) {
    p <- .rename_paper_a4(lines)
    lines <- p$lines
    if (p$done) rows <- rbind(rows, .rename_rows("", "page", "page: rtf_page: (no paper_size)",
                                                  "page: rtf_page: paper_size: A4"))
  }
  .rename_write(lines, f)
  rows$file <- .rename_rel(f, study_dir)
  rows
}

# A report's lines with `paper_size: A4` in its `page: rtf_page:` (`done`:
# FALSE when the report says its paper already, or its `page:` is a flow
# map that has `rtf_page` -- that one left as written, for a hand)
.rename_paper_a4 <- function(lines) {
  at <- grep("^page:", lines)
  if (!length(at)) {
    return(list(lines = c(lines, "page:", "  rtf_page: {paper_size: A4}"), done = TRUE))
  }
  at <- at[[1L]]
  rest <- trimws(sub("#.*$", "", sub("^page:", "", lines[[at]])))
  if (startsWith(rest, "{")) {
    if (grepl("rtf_page", rest, fixed = TRUE)) return(list(lines = lines, done = FALSE))
    lines[[at]] <- sub("{", if (grepl("^\\{\\s*\\}", rest)) "{rtf_page: {paper_size: A4}" else
      "{rtf_page: {paper_size: A4}, ", lines[[at]], fixed = TRUE)
    return(list(lines = lines, done = TRUE))
  }
  # (the block: the lines below that are indented, blank or comments)
  end <- at
  while (end < length(lines) && grepl("^(\\s|$|#)", lines[[end + 1L]])) end <- end + 1L
  body <- if (end > at) (at + 1L):end else integer()
  kids <- body[grepl("^\\s+[^\\s#]", lines[body], perl = TRUE)]
  ind <- if (length(kids)) sub("^(\\s+).*$", "\\1", lines[[kids[[1L]]]]) else "  "
  rp <- kids[startsWith(lines[kids], paste0(ind, "rtf_page:"))]
  if (!length(rp)) {
    return(list(lines = append(lines, paste0(ind, "rtf_page: {paper_size: A4}"), at), done = TRUE))
  }
  rp <- rp[[1L]]
  val <- trimws(sub("#.*$", "", sub("^\\s*rtf_page:", "", lines[[rp]])))
  if (grepl("paper_size", val, fixed = TRUE)) return(list(lines = lines, done = FALSE))
  if (startsWith(val, "{")) {
    lines[[rp]] <- sub("{", if (grepl("^\\{\\s*\\}", val)) "{paper_size: A4" else "{paper_size: A4, ",
                       lines[[rp]], fixed = TRUE)
    return(list(lines = lines, done = TRUE))
  }
  # (rtf_page's block: the lines below indented more than it)
  deeper <- integer()
  for (k in kids[kids > rp]) {
    if (nchar(sub("^(\\s+).*$", "\\1", lines[[k]])) <= nchar(ind)) break
    deeper <- c(deeper, k)
  }
  if (any(grepl("^\\s+paper_size:", lines[deeper]))) return(list(lines = lines, done = FALSE))
  ind2 <- if (length(deeper)) sub("^(\\s+).*$", "\\1", lines[[deeper[[1L]]]]) else paste0(ind, "  ")
  list(lines = append(lines, paste0(ind2, "paper_size: A4"), rp), done = TRUE)
}

# The lines of a definition's `extends:` (the key's line and its block
# list's), as indices of `lines`
.rename_extends_at <- function(lines) {
  at <- grep("^extends:", lines)
  if (!length(at)) return(integer())
  at <- at[[1L]]
  end <- at
  while (end < length(lines) && grepl("^(\\s+-|\\s*$|\\s+#)", lines[[end + 1L]])) end <- end + 1L
  at:end
}

# One series folder of a study's copy (`dir`): in the bundled series, its
# template files renamed and their `name:` and `extends:` rewritten; in
# another series, an `extends:` that names an old bundled name it has no
# file of rewritten.  Its copied.yml follows (keys, source names, md5).
.rename_series <- function(dir, study_dir, spec, bundled) {
  tdir <- .series_templates_dir(dir)
  if (!dir.exists(tdir)) return(.rename_rows())
  rows <- .rename_rows()
  cy <- file.path(dir, "copied.yml")
  copied <- if (file.exists(cy)) .yaml_read(cy) else NULL
  if (!is.list(copied)) copied <- list()
  ckey <- function(name) paste0(.series_templates_dir(), "/", name, ".yml")
  pre <- list()
  moved <- character()
  have <- function() sub("[.]yml$", "", list.files(tdir, "[.]yml$"))
  if (bundled) {
    # (the A4 styles last: they become a Letter style's name only when the
    # study has no copy of that one)
    olds <- intersect(c(setdiff(names(.tpl_renamed), .tpl_renamed_a4), .tpl_renamed_a4), have())
    for (old in olds) {
      new <- .tpl_renamed[[old]]
      from <- .series_template_file(dir, old)
      to <- .series_template_file(dir, new)
      if (file.exists(to)) {
        if (!old %in% .tpl_renamed_a4) {
          stop("tfl_spec_rename_templates(): ", .rename_rel(dir, study_dir), " has both ", old,
               ".yml and ", new, ".yml: keep one of them, then run it again.", call. = FALSE)
        }
        bk <- file.path(spec, ".backup", .rename_rel(from, spec))
        dir.create(dirname(bk), recursive = TRUE, showWarnings = FALSE)
        file.rename(from, bk)
        moved <- c(moved, old)
        rows <- rbind(rows, .rename_rows(.rename_rel(bk, study_dir), "removed", old, new))
        next
      }
      pre[[new]] <- .rename_md5(from)
      file.rename(from, to)
      rows <- rbind(rows, .rename_rows(.rename_rel(to, study_dir), "file name",
                                       paste0(old, ".yml"), paste0(new, ".yml")))
      lines <- .read_utf8(to)
      nl <- grep(sprintf("^name:\\s*%s\\s*(#.*)?$", old), lines)
      if (length(nl)) {
        lines[nl] <- sub(old, new, lines[nl], fixed = TRUE)
        .rename_write(lines, to)
        rows <- rbind(rows, .rename_rows(.rename_rel(to, study_dir), "name", old, new))
      }
      if (!is.null(copied[[ckey(old)]])) {
        e <- copied[[ckey(old)]]
        copied[[ckey(old)]] <- NULL
        if (identical(e$from$template, old)) e$from$template <- new
        copied[[ckey(new)]] <- e
        rows <- rbind(rows, .rename_rows(.rename_rel(cy, study_dir), "copied.yml", ckey(old), ckey(new)))
      }
    }
    for (old in moved) copied[[ckey(old)]] <- NULL
  }
  for (t in have()) {
    f <- .series_template_file(dir, t)
    lines <- .read_utf8(f)
    at <- .rename_extends_at(lines)
    if (!length(at)) next
    # (the key's own line without the key: only the names are rewritten)
    val <- lines[at]
    val[[1L]] <- sub("^extends:", "", val[[1L]])
    done <- character()
    for (old in names(.tpl_renamed)) {
      if (!bundled && old %in% have()) next
      re <- .rename_re(old)
      if (!any(grepl(re, val, perl = TRUE))) next
      val <- gsub(re, .tpl_renamed[[old]], val, perl = TRUE)
      done <- c(done, old)
    }
    if (!length(done)) next
    val[[1L]] <- paste0("extends:", val[[1L]])
    lines[at] <- val
    if (is.null(pre[[t]])) pre[[t]] <- .rename_md5(f)
    .rename_write(lines, f)
    rows <- rbind(rows, .rename_rows(.rename_rel(f, study_dir), "extends", done, unname(.tpl_renamed[done])))
  }
  # (copied.yml's md5 is the file's when it was copied: a file the study had
  # not changed keeps saying so, one it had changed still differs)
  for (t in names(pre)) {
    e <- copied[[ckey(t)]]
    f <- .series_template_file(dir, t)
    if (!is.null(e) && file.exists(f) && identical(as.character(e$md5), pre[[t]])) {
      copied[[ckey(t)]]$md5 <- .rename_md5(f)
    }
  }
  if (file.exists(cy) && length(pre) + length(moved)) .rename_copied_write(copied, cy)
  rows
}

# A file's md5
.rename_md5 <- function(f) unname(as.character(tools::md5sum(f)))

# copied.yml written as tflplanner writes it (its entries by key)
.rename_copied_write <- function(entries, f) {
  body <- if (length(entries)) yaml::as.yaml(entries[order(names(entries))]) else "{}\n"
  .rename_write(c("# copied.yml: written by tflplanner (tfl_copy_templates(), tfl_recopy_templates());",
                  "# do not edit by hand.", sub("\n$", "", body)), f)
}

# The study's Excel workbooks (any .xlsx under its folder): each cell that
# holds an old `<series>/<old>` name, listed and not changed
.rename_xlsx <- function(study_dir) {
  files <- sort(list.files(study_dir, "[.]xlsx$", recursive = TRUE, full.names = TRUE))
  files <- files[!startsWith(basename(files), "~$")]
  rows <- .rename_rows()
  for (f in files) {
    sheets <- tryCatch(readxl::excel_sheets(f), error = function(e) character())
    for (sh in sheets) {
      # (anchored at A1: a cell's row and column are its place in the sheet)
      d <- tryCatch(suppressMessages(readxl::read_excel(f, sh, col_names = FALSE, col_types = "text",
                                                        range = readxl::cell_limits(c(1L, 1L), c(NA, NA)))),
                    error = function(e) NULL)
      if (is.null(d) || !nrow(d)) next
      for (j in seq_along(d)) {
        v <- d[[j]]
        for (old in names(.tpl_renamed)) {
          hit <- which(!is.na(v) & grepl(.rename_re(old, series = TRUE), v, perl = TRUE))
          if (!length(hit)) next
          rows <- rbind(rows, .rename_rows(.rename_rel(f, study_dir),
                                           sprintf("xlsx:%s!%s%d", sh, .rename_col(j), hit),
                                           paste0(.tpl_renamed_series, "/", old),
                                           paste0(.tpl_renamed_series, "/", .tpl_renamed[[old]]),
                                           "not changed"))
        }
      }
    }
  }
  rows
}

# A column's letters (1 -> A, 27 -> AA)
.rename_col <- function(j) {
  out <- ""
  while (j > 0L) {
    r <- (j - 1L) %% 26L
    out <- paste0(LETTERS[r + 1L], out)
    j <- (j - 1L) %/% 26L
  }
  out
}
