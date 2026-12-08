# A company workbook's look moved into a series (canon 12-05, 3d2b3ca): the
# rows with no `output_id` on the page and table sheets -- the study-wide
# defaults a company standard used to copy into each study -- written into
# one series' files.  The sheets hold reports only (da781b1, #1078): a look
# is a series' (`standard_letter.yml` `page:`, `standard_table_style.yml`
# `content:`, canon 12-07),
# and tfl_yaml_from_sheets() writes into no series.  This is the converter's
# old "P10" write (tflspec 6a6a3975e R/convert.R), now its own step, into
# the one series folder it is given (a study may have several, 54f066e).

#' Write a workbook's study-wide look into a series
#'
#' A company standard kept as a workbook says its look in the rows with a
#' blank `output_id` of the page and table sheets: the page (paper, margins,
#' font and size), the running header and footer lines, and the table cards
#' every table starts from (cells, stub, blank rows, column header, columns,
#' style).  Those rows used to be copied into each study's defaults; a look
#' is now a series' (a study takes it by copying the series:
#' tflplanner::tfl_copy_templates()).  This writes those rows into the
#' files of one series:
#'
#' * the page rows (`page`, `report`, `header`, `footer`, `titles`,
#'   `footnotes`) are the `page:` of `templates/standard_letter.yml`,
#'   complete (the series' standard page style; its other page styles,
#'   `small_letter`, `standard_a4`, `small_a4`, are left as they are).  A band's lines are its
#'   `first` block, but the lines numbered above every report row's line of
#'   that band in the sheets, which are its `last` block (a report's own
#'   lines print between the two);
#' * the table rows are the `content:` of `templates/standard_table_style.yml`,
#'   complete: the cards, each with its `id:` (`cells`, `stub` ...; a
#'   report's card of the same id replaces it).  A table's making card
#'   `normalize_ard()` is not written for it: every table's content starts
#'   with one (canon 12-01); a `normalize_ard()` the rows give arguments to
#'   is written, first.
#'
#' `series.yml` is not changed: no row of the sheets is a series value.
#' The rest of each file stays as it is; a file already as it would be
#' written is not written again, so a second call with the same sheets
#' changes nothing.
#'
#' What is not a series' look is left out, each listed in `not_converted`:
#' the report rows (a report's rows are its own file,
#' [tfl_yaml_from_sheets()]; how many is said in the message), the tokens
#' (the `tokens` sheet's rows with no report are a study's: its own in
#' `study.yml` `tokens:`, a company's -- `COMPANY`, `STATUS` -- in its
#' `spec/options.yml` `tokens:`), a sheet or a column the table spec has
#' not got, the `study` sheet's settings and
#' the report sheet's `file` and `program` (a study's), the rows of a page
#' configuration of the sheets (`@<name>`, an old form: a series' other
#' style is a definition file of the series, `templates/<name>.yml`) and a page column that is no page setting.  One
#' message says what was written and what was left out.
#'
#' @param sheets The sheets list as [tfl_yaml_from_sheets()] takes it.  Only
#'   `sheets$table` is read: the table spec's sheets, a named list of data
#'   frames (or a [tfl_table_spec()], [tfl_read_table_spec()] of the
#'   workbooks) -- `page`, `report`, `header`, `footer`, `titles`,
#'   `footnotes`, `tokens`, `tables`, `variables`, `cells`, `digits`,
#'   `layout`, `columns`, `style`, `cell_styles`, `col_header` -- each with
#'   its columns as the table spec names them; its rows with a blank
#'   `output_id` (`NA` or `""`; a sheet with no `output_id` column: all its
#'   rows) are the ones written.  The page font and size are the `page`
#'   row's `font` and `font_size_half_points`.  For a company workbook:
#'   `list(table = list(header = <its default header rows>, footer = ...,
#'   page = ...))`.  The other elements (`ard`, `planner`, `listing` ...)
#'   are not read.
#' @param series_dir The folder of one series, a copy of a series (its
#'   `series.yml` and `templates/`): the one written into; nothing else is
#'   looked for.
#' @return Invisibly, a list: `paths` (the files set, each as it now is),
#'   `not_converted` (a data frame: `sheet`, `item`, `reason`).
#' @seealso [tfl_yaml_from_sheets()] (the reports of the sheets),
#'   [tfl_series_dir()].
#' @examples
#' # a study with its copy of the series tflspec_v1
#' d <- file.path(tempdir(), "series-look")
#' dir.create(d, showWarnings = FALSE)
#' file.copy(system.file("extdata", "spec-yaml", package = "tflspec"), d, recursive = TRUE)
#' d <- file.path(d, "spec-yaml")
#' # a company workbook's study-wide rows: its header, footer and font size
#' sheets <- list(table = list(
#'   header = data.frame(output_id = NA_character_, line = c("1", "2"),
#'                       left = c("Example Pharma", "Protocol: {STUDY_ID}"),
#'                       right = c("DRAFT", "Page {PAGE} of {TOTAL_PAGES}")),
#'   footer = data.frame(output_id = NA_character_, line = "1",
#'                       left = "{PROGRAM}", right = "{DATETIME}"),
#'   page = data.frame(output_id = NA_character_, font = "Arial",
#'                     font_size_half_points = "18")))
#' r <- tfl_series_look_from_sheets(sheets, file.path(d, "series", "tflspec_v1"))
#' basename(r$paths)
#' # a report on the series' standard_letter takes that page
#' o <- tfl_read_outputs(d)[["T-14-1-1"]]
#' o$template$name
#' pg <- tfl_resolve_output(o, tfl_read_study_spec(d))$page
#' pg$header[["1"]]
#' unlink(dirname(d), recursive = TRUE)
#' @export
tfl_series_look_from_sheets <- function(sheets, series_dir) {
  fn <- "tfl_series_look_from_sheets()"
  if (!is.character(series_dir) || length(series_dir) != 1L || is.na(series_dir) ||
      !nzchar(series_dir)) {
    stop(fn, ": `series_dir` is the folder of one series.", call. = FALSE)
  }
  if (!file.exists(file.path(series_dir, "series.yml"))) {
    stop(sprintf(paste0("%s: %s has no series.yml: give the folder of one series, a copy of a ",
                        "series (its series.yml and templates/)."), fn, series_dir), call. = FALSE)
  }
  if (!is.list(sheets) || is.data.frame(sheets)) {
    stop(fn, ": `sheets` is a list of sheets (`sheets$table`), as tfl_yaml_from_sheets() reads them.",
         call. = FALSE)
  }
  nc <- list()
  note <- function(sheet, item, reason) {
    nc[[length(nc) + 1L]] <<- data.frame(sheet = sheet, item = .na_scalar(item), reason = reason,
                                          stringsAsFactors = FALSE)
  }
  files <- character()
  sp <- sheets$table
  ignored <- 0L
  tokens <- list()
  if (!is.null(sp)) {
    # (a sheet or a column the table spec has not got: said, not read)
    if (!inherits(sp, "tfl_table_spec")) sp <- tfl_table_spec(.look_known(sp, note))
    # (a cell's line breaks as the YAML's; the report sheet's table font
    # size is the table's plan_style(), as the converter reads them)
    sp <- .conv_font_to_style(.conv_lf_sheets(sp))
    sp <- .look_blank_ids(sp)
    # the report rows and the page configurations' rows: not a series' look
    for (s in names(sp)) {
      d <- sp[[s]]
      if (!is.data.frame(d) || !nrow(d) || is.null(d$output_id)) next
      oid <- d$output_id[!is.na(d$output_id)]
      ignored <- ignored + sum(!startsWith(oid, "@"))
      for (p in unique(oid[startsWith(oid, "@")])) {
        note(s, p, paste0("a page configuration of the sheets (an old form): a series' other style is ",
                          "a definition file of the series (templates/<name>.yml)"))
      }
    }
    for (k in .look_study_keys(sp$study)) {
      note("study", k, "a study's setting (study.yml / spec/options.yml), not a series' look")
    }
    rp <- .look_rows(sp$report)
    for (k in intersect(c("file", "program"), names(rp))) {
      if (any(!is.na(rp[[k]]) & nzchar(trimws(rp[[k]])))) {
        note("report", k, "a study's setting (where its files go), not a series' look")
      }
    }

    # the table rows: standard_table_style's cards
    items <- tryCatch(.plan_content_from_sheets(sp, NA_character_), error = function(e) e)
    if (inherits(items, "error")) {
      note("table sheets", "content", paste0("not converted -- ", conditionMessage(items)))
    } else if (length(items)) {
      files <- c(files, .look_put(series_dir, .kind_look("table"), "content",
                                  .items_to_list(.look_card_ids(.look_making_first(items))), fn))
    }

    # the page rows: standard_letter's page, complete; their tokens a study's
    pnote <- function(output, sheet, row, col, reason, value = NA) note(sheet, col, reason)
    pg <- .conv_page(sp, NA_character_, function(d, id) .look_rows(d), pnote)
    tokens <- pg$tokens %||% list()
    pg$tokens <- NULL
    for (b in .page_bands) {
      if (!length(pg[[b]]) || !is.list(pg[[b]])) next
      sb <- .look_band_split(sp, b, pg[[b]])
      pg[[b]] <- Filter(length, list(first = pg[[b]][sb$first], last = pg[[b]][sb$last]))
    }
    for (k in setdiff(names(pg), .page_config_keys)) {
      note("page", k, sprintf("page.%s is not kept in a page configuration", k))
    }
    keep <- pg[intersect(names(pg), .page_config_keys)]
    if (length(keep)) files <- c(files, .look_put(series_dir, .page_style_default, "page", .calls_out(keep), fn))
  }

  # the tokens: a study's (its own in study.yml, a company's in its
  # options.yml, .tokens_not_company()), never the series'
  for (k in names(tokens)) {
    note("tokens", k, paste0("a study's token (its own: study.yml `tokens:`; a company's: its ",
                             "spec/options.yml `tokens:`), not a series' look"))
  }

  nc <- if (length(nc)) do.call(rbind, nc) else
    data.frame(sheet = character(), item = character(), reason = character(), stringsAsFactors = FALSE)
  message(.look_message(fn, series_dir, files, ignored, names(tokens), nrow(nc)))
  invisible(list(paths = unique(files), not_converted = nc))
}

# The sheets of a list the table spec knows, each column it knows as text
# (a sheet with no output_id: all its rows blank-id); the others noted
.look_known <- function(x, note) {
  if (!is.list(x) || is.data.frame(x) || (length(x) && is.null(names(x)))) {
    stop("tfl_series_look_from_sheets(): `sheets$table` is a named list of sheets (data frames).",
         call. = FALSE)
  }
  schema <- c(list(study = c("key", "value")), .ard_spec_schema())
  out <- list()
  for (s in names(x)) {
    d <- x[[s]]
    if (!s %in% names(schema)) {
      note(s, NA_character_, "a sheet the table spec has not got: not read")
      next
    }
    if (is.null(d)) next
    d <- as.data.frame(d, stringsAsFactors = FALSE, check.names = FALSE)
    names(d) <- trimws(names(d))
    for (k in setdiff(names(d), c(schema[[s]], "note"))) {
      note(s, k, sprintf("a column the %s sheet has not got: not read", s))
    }
    d <- d[intersect(names(d), c(schema[[s]], "note"))]
    if (s != "study" && !"output_id" %in% names(d)) d$output_id <- rep(NA_character_, nrow(d))
    for (k in names(d)) d[[k]] <- ifelse(is.na(d[[k]]), NA_character_, as.character(d[[k]]))
    out[[s]] <- d
  }
  out
}

# the sheets' data frames with a blank output_id as NA (a workbook's empty
# cell reads as NA, a typed one as "")
.look_blank_ids <- function(sp) {
  cls <- class(sp)
  sp <- lapply(unclass(sp), function(d) {
    if (is.data.frame(d) && "output_id" %in% names(d)) {
      v <- d$output_id
      d$output_id[!is.na(v) & !nzchar(trimws(v))] <- NA_character_
    }
    d
  })
  class(sp) <- cls
  sp
}

# a sheet's rows with no output_id (the study-wide rows)
.look_rows <- function(d) {
  if (is.null(d) || !nrow(d)) return(d[0, , drop = FALSE])
  if (is.null(d$output_id)) return(d)
  d[is.na(d$output_id), , drop = FALSE]
}

# the study sheet's keys that say something
.look_study_keys <- function(d) {
  if (!is.data.frame(d) || !nrow(d) || is.null(d$key)) return(character())
  v <- if (is.null(d$value)) rep(NA_character_, nrow(d)) else d$value
  unique(d$key[!is.na(d$key) & !is.na(v) & nzchar(trimws(v))])
}

# A table's making card first (canon 12-01): a normalize_ard() the rows say
# goes before the others; none is added (every table's content takes one,
# .making_cards_first())
.look_making_first <- function(items) {
  nz <- vapply(items, function(it) identical(it$fn, "normalize_ard"), NA)
  c(items[nz], items[!nz])
}

# Where a band's lines go in the series' page: a line is a `last` line when
# its number is higher than every report row's number seen for the band in
# the sheets, else a `first` line (the sheets print the lines in the order
# of their numbers; a report's own lines go between the two blocks)
.look_band_split <- function(sp, band, m) {
  d <- sp[[band]]
  rep <- numeric()
  if (!is.null(d) && nrow(d) && !is.null(d$line)) {
    oid <- d$output_id
    own <- !is.na(oid) & nzchar(oid) & !startsWith(oid, "@")
    rep <- suppressWarnings(as.numeric(d$line[own]))
    # (a report row with a study row's number overrides it: it says nothing
    # of where the lines go)
    rep <- rep[!is.na(rep) & !rep %in% suppressWarnings(as.numeric(names(m)))]
  }
  if (!length(rep)) return(list(first = names(m), last = character()))
  num <- suppressWarnings(as.numeric(names(m)))
  last <- names(m)[!is.na(num) & num > max(rep)]
  list(first = setdiff(names(m), last), last = last)
}

# Cards a style holds, each modifier with its `id:` (a report's card of the
# same id replaces it: R/tpl_chain.R .cards_over()): its function without
# `plan_`, `_2` ... for a second; a making card takes none
.look_card_ids <- function(items) {
  creators <- .tpl_creators()
  seen <- character()
  lapply(items, function(it) {
    if (it$fn %in% creators || !is.null(it[["id"]])) return(it)
    base <- sub("^plan_", "", it$fn)
    k <- sum(seen == base) + 1L
    seen <<- c(seen, base)
    it$id <- if (k == 1L) base else paste0(base, "_", k)
    it
  })
}

# Sets the top-level `key` of the series' style `templates/<style>.yml` to
# `value`, the rest of the file as it is; the file's path.  A file that
# would not change is not written.  A style the series has not got stops
.look_put <- function(series_dir, style, key, value, fn) {
  f <- file.path(series_dir, "templates", paste0(style, ".yml"))
  if (!file.exists(f)) {
    stop(sprintf("%s: the series %s has no %s (%s): the sheets' study-wide rows go there.",
                 fn, basename(series_dir), style, f), call. = FALSE)
  }
  old <- readLines(f, warn = FALSE, encoding = "UTF-8")
  lines <- old
  at <- grep(paste0("^", key, ":"), lines)
  block <- strsplit(sub("\n$", "", yaml::as.yaml(stats::setNames(list(value), key),
                                                  indent.mapping.sequence = TRUE,
                                                  handlers = .yaml_out_handlers())), "\n")[[1L]]
  if (length(at)) {
    at <- at[[1L]]
    top <- which(grepl("^[A-Za-z_]", lines) & seq_along(lines) > at)
    end <- if (length(top)) top[[1L]] - 1L else length(lines)
    # (a comment above the next key stays with it)
    while (end > at && grepl("^(#|[[:space:]]*$)", lines[end])) end <- end - 1L
    lines <- c(lines[seq_len(at - 1L)], block, if (end < length(lines)) lines[(end + 1L):length(lines)])
  } else {
    lines <- c(lines, block)
  }
  if (!identical(enc2utf8(lines), enc2utf8(old))) writeLines(enc2utf8(lines), f, useBytes = TRUE)
  f
}

# the one message: what was written, the report rows ignored, the tokens
# left out
.look_message <- function(fn, series_dir, files, ignored, tokens, n_nc) {
  wrote <- if (length(files)) paste(basename(unique(files)), collapse = ", ") else "nothing"
  series <- basename(normalizePath(series_dir, "/", mustWork = FALSE))
  tk <- function(x) if (length(x)) paste(x, collapse = ", ") else "none"
  paste0(fn, ": the study-wide rows into ", series, ": ", wrote, ".\n",
         "  ", ignored, " report row(s) ignored (a report's rows are its own file: ",
         "tfl_yaml_from_sheets()).\n",
         "  Tokens left out (a study's, not a series' look: its own in study.yml `tokens:`, a ",
         "company's in its spec/options.yml `tokens:`): ", tk(tokens), ".\n",
         "  ", n_nc, " item(s) not converted: `not_converted`.")
}
