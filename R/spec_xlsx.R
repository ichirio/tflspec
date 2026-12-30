# The flat view of the YAML spec: the parts that are rows (the report list,
# the data catalog, the analyses, code lists, tokens, the lines of a header
# or footer, a listing's columns) written to a workbook to be read in Excel,
# one row a thing, keyed as today's sheets are (output_id: the report;
# the sheets hold reports only, no study-wide look rows).  What a sheet cannot
# hold -- the layers of `content:`, `!r` values, nested calls, a figure's
# plot -- is listed on `_not_in_xlsx`.  Design: spec-format-redesign 5.

#' Write the flat view of a study's YAML spec as a workbook
#'
#' Reads the study's YAML spec (`tfl_read_study_spec()`,
#' `tfl_read_outputs()`; the files as written, not layered) and writes the
#' parts that are rows to `path` (a sheet with no rows is not written, except `_not_in_xlsx`):
#' `toc`, `datasets`, `populations`, `records`, `objects`, `analysis_data`, `analyses`, `codelists`, `tokens`, `header`, `footer`,
#' `titles`, `footnotes`, `page`, `report`, `listing_cols`, and
#' `_not_in_xlsx` (what the workbook does not hold: `content:`, `!r`
#' values, nested calls, a figure's plot, the data catalog's `groups`).  Lists are written `a | b`;
#' R text as it is (the columns that hold R are known).  On the `header`,
#' `footer`, `titles` and `footnotes` sheets, `line` is the YAML key: a line
#' number, or `first 4` / `last 1` for an entry of the
#' `first:` / `last:` block (`first` with `(none)` for the block's own
#' `!unset`); a line key of any other form stops.  The workbook is a
#' view for Excel.
#'
#' @param dir The study folder (or its `spec/`).
#' @param path The workbook to write.
#' @return Invisibly, a list: `path`, `sheets` (the names written),
#'   `not_in_xlsx` (a data frame: `output`, `part`, `reason`).
#' @examples
#' d <- tempfile("study")
#' dir.create(d)
#' file.copy(system.file("extdata", "spec-yaml", package = "tflspec"), d,
#'           recursive = TRUE)
#' f <- tempfile(fileext = ".xlsx")
#' tfl_write_spec_xlsx(file.path(d, "spec-yaml"), f)
#' openxlsx::getSheetNames(f)
#' unlink(c(d, f), recursive = TRUE)
#' @export
tfl_write_spec_xlsx <- function(dir, path) {
  .ard_need("openxlsx", "tfl_write_spec_xlsx()")
  s <- tfl_read_study_spec(dir)
  outs <- tfl_read_outputs(dir)
  nx <- list()
  note <- function(output, part, reason) {
    nx[[length(nx) + 1L]] <<- data.frame(output = output, part = part, reason = reason,
                                         stringsAsFactors = FALSE)
  }
  sheets <- list()
  add_rows <- function(sheet, rows) {
    if (!length(rows)) return()
    sheets[[sheet]] <<- c(sheets[[sheet]], rows)
  }
  # toc
  add_rows("toc", lapply(s$toc$outputs %||% list(), function(e) .flat_map(e, "toc", NA, note)))
  # the data catalog
  add_rows("datasets", lapply(s$data$datasets %||% list(), function(e) .flat_map(e, "datasets", NA, note)))
  add_rows("populations", lapply(s$data$populations %||% list(), function(e) .flat_map(.where_of(e), "populations", NA, note)))
  add_rows("records", .flat_records_rows(s, note))
  add_rows("objects", .flat_study_objects_rows(s, note))
  # (condition-defined groups have no sheet in this workbook: said, not dropped, #689)
  if (length(s$data$groups)) {
    note(NA_character_, "groups", "condition-defined groups (data.yml groups:) have no sheet in this workbook")
  }
  # (the study's look -- its copied series' `standard` page and
  # `style_table` cards -- is a series edit, made in that series' copy: no
  # rows with a blank output_id, #1078; the study's own tokens are such rows)
  .flat_tokens(.study_tokens(s, fields = FALSE), NA_character_, add_rows)
  # each report
  for (id in names(outs)) {
    o <- outs[[id]]
    if (inherits(o$content, "tfl_r")) note(id, "content", "the content as R code is not rows")
    else if (length(o$content)) note(id, "content", "the layers (content) are not rows")
    add_rows("objects", .flat_report_objects_rows(o, id, note))
    # (the report's set, its data's, is the set of its subjects definition: .rows_set())
    for (e in o$ard$analysis_data %||% list()) {
      e <- .entry_pop_inject(e, .rows_set(o), .pop_from(s$data$populations, .rows_set(o)))
      if (!is.null(e[["where"]])) e[["where"]] <- .where_cell(e[["where"]])
      add_rows("analysis_data", list(.flat_map(c(list(output_id = id), e), "analysis_data", id, note)))
    }
    for (e in o$ard$analyses %||% list()) {
      if (!is.null(e$denominator)) e$denominator <- .den_cell(e$denominator)
      if ("by" %in% names(e) && !length(e$by)) e$by <- tfl_unset()
      e <- .where_of(e)
      add_rows("analyses", list(.flat_map(c(list(output_id = id), e), "analyses", id, note)))
    }
    if (!is.null(o$data)) {
      for (k in setdiff(names(o$data), c("source", "dataset", "where", "sort"))) {
        note(id, paste0("data.", k), "not rows (code, steps, objects)")
      }
    }
    for (v in names(.written_codelists(o$codelists))) {
      l <- o$codelists[[v]]
      # (a reference to the study's list: its rows, the study's codes and
      # labels, each with the reference in its `list` cell, which an import
      # reads; one the study has not got: the cell alone)
      if (.cl_is_ref(l)) {
        lc <- .cl_ref_cell(l, paste0("tfl_write_spec_xlsx(): ", id, ", ", v))
        add_rows("codelists", lapply(.cl_ref_rows_or_cell(l, v, s$codelists, id), function(e)
          c(list(output_id = id, variable = v), e, list(list = lc))))
      } else {
        add_rows("codelists", lapply(l, function(e) c(list(output_id = id, variable = v), e)))
      }
    }
    .flat_page(o$page, id, add_rows, note)
    # (the report's rows of the tokens sheet are its top-level `tokens:`)
    .flat_tokens(o$tokens, id, add_rows)
    if (o$kind == "listing") {
      pl <- if (inherits(o$content, "tfl_r")) list() else Filter(function(it) identical(it$fn, "plan_listing"), o$content)
      cols <- if (length(pl)) Filter(function(cl) inherits(cl, "tfl_call"), pl[[1L]]$args$cols %||% list()) else list()
      add_rows("listing_cols", lapply(cols, function(cl) .flat_map(c(list(output_id = id), cl$args), "listing_cols", id, note)))
      nx <- Filter(function(r) !(identical(r$output, id) && identical(r$part, "content")), nx)
      if ((!inherits(o$content, "tfl_r") && length(o$content) > 1L) || (length(pl) && length(setdiff(names(pl[[1L]]$args), "cols")))) note(id, "content", "the listing's plan (type, blanks, pages) is not rows")
    }
    for (k in setdiff(names(o), c(.output_fields))) note(id, k, "a figure's own part (plot, plots, compose, template)")
  }
  # the workbook
  wb <- openxlsx::createWorkbook()
  written <- character()
  order <- c("toc", "datasets", "populations", "records", "objects", "groups", "analysis_data", "analyses", "codelists",
             "tokens", "header", "footer", "titles", "footnotes", "page", "report", "listing_cols")
  for (sh in intersect(order, names(sheets))) {
    d <- .rows_frame(sheets[[sh]])
    openxlsx::addWorksheet(wb, sh)
    openxlsx::writeData(wb, sh, d, keepNA = FALSE)
    openxlsx::freezePane(wb, sh, firstRow = TRUE)
    written <- c(written, sh)
  }
  nxd <- if (length(nx)) do.call(rbind, nx) else
    data.frame(output = character(), part = character(), reason = character(), stringsAsFactors = FALSE)
  openxlsx::addWorksheet(wb, "_not_in_xlsx")
  openxlsx::writeData(wb, "_not_in_xlsx", nxd, keepNA = FALSE)
  written <- c(written, "_not_in_xlsx")
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  invisible(list(path = path, sheets = written, not_in_xlsx = nxd))
}

# the rows the records and objects sheets are written from (also what the
# import compares an edited sheet with, tfl_import_spec_xlsx())
# a map whose `where` is one condition text (a list of conditions is "and")
.where_of <- function(e) {
  if (is.list(e) && !is.null(e[["where"]]) && !inherits(e[["where"]], c("tfl_unset", "tfl_call"))) e[["where"]] <- .where_flat(e[["where"]])
  e
}
.flat_records_rows <- function(s, note) {
  lapply(s$data$records %||% list(), function(e) {
    m <- .flat_map(.where_of(e), "records", NA, note); m$record_id <- m$id; m$id <- NULL; m
  })
}
.flat_study_objects_rows <- function(s, note) {
  lapply(s$data$objects %||% list(), function(e) .flat_map(e, "objects", NA, note))
}
.flat_report_objects_rows <- function(o, id, note) {
  lapply(o$ard$objects %||% list(), function(e) .flat_map(c(list(output_id = id), e), "objects", id, note))
}

# a map as one row of text cells: scalars as they are, vectors `a | b`, an
# !r as its text, an !unset as "(none)", a map or a call noted
.flat_map <- function(m, sheet, output, note) {
  out <- list()
  for (k in names(m)) {
    v <- m[[k]]
    if (is.null(v) || (is.atomic(v) && length(v) == 1L && is.na(v))) next
    if (inherits(v, "tfl_unset")) { out[[k]] <- "(none)"; next }
    if (inherits(v, "tfl_r")) { out[[k]] <- as.character(v); next }
    if (inherits(v, "tfl_call")) { note(output, paste0(sheet, ".", k), "a nested call"); next }
    if (is.list(v)) {
      if (!is.null(names(v))) { note(output, paste0(sheet, ".", k), "a map (not one cell)"); next }
      v <- unlist(v)
    }
    if (is.logical(v)) v <- ifelse(v, "TRUE", "FALSE")
    out[[k]] <- paste(as.character(v), collapse = " | ")
  }
  out
}

# a scope's tokens (a map) as rows of the tokens sheet
.flat_tokens <- function(tokens, id, add_rows) {
  if (!length(tokens)) return(invisible())
  add_rows("tokens", lapply(names(tokens), function(n) {
    v <- tokens[[n]]
    list(output_id = id, name = n, value = if (inherits(v, "tfl_unset")) "(none)" else as.character(v))
  }))
  invisible()
}

# the page parts of one scope as rows of the band, tokens, page and report sheets.
# A band's line is its YAML key: a number for a body line, `<block> <n>` for
# an entry of the first: / last: block (`first 4`, `last 1`), the block's
# name alone for the block's own !unset; "(none)" is !unset.  The flat
# workbook is the YAML as rows (canon 12-04); a key it does not know stops,
# never a hollow row.
.flat_page <- function(page, id, add_rows, note) {
  if (is.null(page) || !length(page)) return()
  row_of <- function(line, cells) {
    r <- list(output_id = id, line = line)
    if (inherits(cells, "tfl_unset")) { r$left <- "(none)"; return(r) }
    for (cn in c("left", "center", "right")) {
      v <- cells[[cn]]
      if (!is.null(v)) r[[cn]] <- if (inherits(v, "tfl_unset")) "(none)" else as.character(v)
    }
    r
  }
  for (s in .page_bands) {
    m <- page[[s]]
    if (is.null(m) || !length(m) || inherits(m, "tfl_unset")) next
    rows <- list()
    for (line in names(m)) {
      cells <- m[[line]]
      if (line %in% .page_blocks && !inherits(cells, "tfl_unset")) {
        for (k in names(cells)) {
          .flat_line_place(paste(line, k), .flat_where(id, s))
          rows[[length(rows) + 1L]] <- row_of(paste(line, k), cells[[k]])
        }
        next
      }
      at <- .flat_line_place(line, .flat_where(id, s))
      if (!is.na(at$block) && is.na(at$key) && !inherits(cells, "tfl_unset")) {
        stop(.flat_where(id, s), ": block `", line, "` is not a list of lines.", call. = FALSE)
      }
      rows[[length(rows) + 1L]] <- row_of(line, cells)
    }
    add_rows(s, rows)
  }
  .flat_tokens(page$tokens, id, add_rows)
  pr <- .page_columns(page)
  for (s in c("page", "report")) {
    if (length(pr[[s]])) add_rows(s, list(c(list(output_id = id), pr[[s]])))
  }
  for (k in setdiff(names(page), .page_known)) {
    note(id, paste0("page.", k), "no sheet for it")
  }
}

# where a band's row is, for a stop: "the flat workbook: report DM page.header"
.flat_where <- function(id, band) {
  sprintf("the flat workbook: %s page.%s", if (is.na(id)) "the study's" else paste0("report ", id), band)
}

# a band's line (`4`, `first 4`, `first`) as where it is in the band:
# list(block, key); block NA for a body line, key NA for a block's own
# !unset.  Anything else stops: the flat workbook never writes or reads a
# line it does not know as a hollow row.
.flat_line_place <- function(line, where) {
  p <- strsplit(trimws(line), "[[:space:]]+")[[1L]]
  if (length(p) == 1L && grepl("^[0-9]+$", p)) return(list(block = NA_character_, key = p))
  if (length(p) == 1L && p %in% .page_blocks) return(list(block = p, key = NA_character_))
  if (length(p) == 2L && p[[1L]] %in% .page_blocks && grepl("^[0-9]+$", p[[2L]])) {
    return(list(block = p[[1L]], key = p[[2L]]))
  }
  stop(sprintf(paste0("%s: line `%s` is not a line number, `<block> <number>` (%s) nor a block's ",
                      "name with (none)."), where, line, paste(.page_blocks, collapse = ", ")), call. = FALSE)
}

# rows (lists of scalars) as one data frame of text, the columns in the
# order they first appear
.rows_frame <- function(rows) {
  cols <- unique(unlist(lapply(rows, names)))
  d <- as.data.frame(lapply(cols, function(cn) vapply(rows, function(r) {
    v <- r[[cn]]
    if (is.null(v)) NA_character_ else as.character(v)[1L]
  }, "")), stringsAsFactors = FALSE)
  names(d) <- cols
  d
}
