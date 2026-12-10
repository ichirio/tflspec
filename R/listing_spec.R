# ============================================================================
#  A listing: its definition (two sheets) -> the R code, or the pages
# ----------------------------------------------------------------------------
#  A listing is defined like a table, in rows: which data (a dataset of the
#  study's data catalog and a condition), in which order, over how many rows
#  a page, and its columns (rtfreporter's listing_col(): the variables
#  stacked in a column, the header, the width, whether a repeated value is
#  printed once).  The definition is a workbook of two sheets, `listings`
#  (one row a listing) and `listing_cols` (one row a column), keyed by
#  output_id -- the sheets tflplanner's listing_figure_spec.xlsx has.
#
#  From it, tfl_listing_code() writes the program (read the data, subset,
#  rework, sort, lay out with rtfreporter's listing_spec() / as_rtftables())
#  and tfl_listing() makes the same pages from data in hand.  How a listing
#  is laid out on the page stays rtfreporter's; this only calls it.
# ============================================================================

#' The code that reads one dataset of a data catalog
#'
#' Writes `adsl <- haven::read_xpt("data/adam/adsl.xpt")` (the reader follows
#' the file's extension: `.rds`, `.xpt`, `.sas7bdat`, `.csv`, `.parquet`, and `.rda` /
#' `.RData` holding one dataset)
#' into an object named after the dataset, its derived columns, and
#' `adsl <- blank_as_na(adsl)` (a blank text value is `NA`, as in the
#' study's `study$adam`; `blank_as_na()` is a study helper,
#' [tfl_helpers_code()]); with `adam_meta`, then the levels of the code
#' lists it maps to the dataset's variables, as `study$adam` has them:
#' `adsl <- set_levels(adsl, SEX = adam_codes("CL.SEX"))` (the program
#' writes `study$adam_meta` before it, [tfl_listing_code()]).
#'
#' @param datasets The data catalog: a data frame with `dataset`, `path`
#'   and `derive` (`NAME = R expression`, `|` between them), as the
#'   `datasets` sheet of an [tfl_ard_spec()].
#' @param dataset The dataset to read.
#' @param adam_meta The study's ADaM metadata whose levels the read puts on
#'   (an ARD definition's `adam_meta`, which a YAML study's carries under
#'   `settings: adam_levels: define_xml` or `define_spec`); `NULL` (default): none.
#' @return The code, one element per line.  A dataset the catalog does not
#'   have gives a `stop()` line, so the program says so when it runs.
#' @export
tfl_read_data_code <- function(datasets, dataset, adam_meta = NULL) {
  r <- datasets[!is.na(datasets$dataset) & datasets$dataset == dataset, ,
                drop = FALSE]
  if (!nrow(r) || is.na(r$path[1L])) {
    return(sprintf("stop(\"tflspec: dataset %s is not in the data catalog.\")",
                   dataset))
  }
  # (the study's setup file has read it, with its derive: tflspec.study_setup)
  if (isTRUE(getOption("tflspec.study_setup"))) return(character())
  obj <- .r_name(dataset)
  # (the blanks as NA after the derive, then adam_meta's levels, as
  # study$adam has them)
  lv <- .adam_meta_step(adam_meta, dataset)
  .drop_attached_ns(c(sprintf("%s <- %s", obj, .reader(r$path[1L])),
                      .derive_code(obj, r$derive[1L]),
                      sprintf("%s <- blank_as_na(%s)", obj, obj),
                      if (!is.null(lv)) {
                        paste(obj, "<-", .lay(.cl(lv$fn, c(list(obj), lv$args)), lead = nchar(obj) + 4L))
                      }))
}

.r_sort <- function(sort) {
  s <- .split_bar(sort)
  if (!length(s)) return(NULL)
  keys <- vapply(s, function(k) {
    if (startsWith(k, "-")) sprintf("dplyr::desc(%s)", substring(k, 2L)) else k
  }, "")
  sprintf("dplyr::arrange(%s)", paste(keys, collapse = ", "))
}

# a label as the sheet writes it: `\n` (two characters) is a line break
.listing_label <- function(x) gsub("\\n", "\n", x, fixed = TRUE)

.r_label <- function(x) encodeString(.listing_label(x), quote = "\"")

# ---- the definition --------------------------------------------------------

.listing_sheets <- list(
  listings     = c("output_id", "type", "dataset", "data", "population_id", "where", "sort",
                   "max_rows", "blank_row", "wrap", "align", "record", "content_more"),
  listing_cols = c("output_id", "vars", "label", "width", "sep", "align",
                   "collapse_repeats", "more"))

# the arguments the sheets' columns say: plan_listing()'s on the listings
# row, listing_col()'s on its listing_cols row; the rest go as YAML in
# content_more / more
.listing_row_said <- c("type", "wrap", "align", "record")
.listing_col_said <- c("vars", "label", "width", "sep", "align", "collapse_repeats")

# what the sheets' columns cannot say, as YAML text for a cell: content
# items (`- fn: {args}`), or a column's other arguments (a map); and back.
# The listings' content_more / more and the tables' content_more (#447, #448).
# `!sheet`: an argument whose value is on the sheets in another form
# (.sheet_mark(), R/sheets_check.R)
.sheet_more_out <- function(x, items = FALSE) {
  y <- if (items) .items_to_list(x) else .calls_out(x)
  h <- c(.yaml_out_handlers(), list(tfl_sheet = .sheet_mark_out))
  txt <- yaml::as.yaml(y, indent.mapping.sequence = TRUE, handlers = h)
  sub("\n$", "", txt)
}
.sheet_more_in <- function(txt, items = FALSE) {
  if (is.null(txt) || is.na(txt) || !nzchar(trimws(txt))) return(if (items) list() else NULL)
  y <- yaml::yaml.load(txt, handlers = c(.yaml_handlers(), list(sheet = .sheet_mark_in)))
  if (items) lapply(y, .item_from_list) else .calls_in(y)
}

# a sheet as the definition keeps it: its columns, in order, as text; blank
# cells NA; rows with nothing but an output_id dropped
.listing_sheet <- function(d, sheet) {
  cols <- .listing_sheets[[sheet]]
  d <- if (is.null(d)) data.frame() else as.data.frame(d, stringsAsFactors = FALSE)
  n <- nrow(d)
  out <- lapply(cols, function(c) {
    v <- if (c %in% names(d)) trimws(as.character(d[[c]])) else
      rep(NA_character_, n)
    v[!is.na(v) & !nzchar(v)] <- NA
    v
  })
  out <- as.data.frame(stats::setNames(out, cols), stringsAsFactors = FALSE)
  out <- out[rowSums(!is.na(out[setdiff(cols, "output_id")])) > 0, ,
             drop = FALSE]
  rownames(out) <- NULL
  out
}

#' A listing definition: read, write and check it
#'
#' A listing is defined in two sheets, keyed by `output_id`:
#'
#' * `listings`, one row a listing: `output_id`; `type` (an rtfreporter
#'   listing type, blank for the default); `dataset` (of the data catalog);
#'   `where` (an R condition on its columns); `sort` (variables, `|` between
#'   them, `-` in front for descending); `max_rows` (rows a page);
#'   `blank_row` (`TRUE` / `FALSE`: a blank row after each record; blank:
#'   the type's); `wrap` (the name of an R function that breaks a cell into
#'   lines, `listing_spec(wrap = )`; blank: the type's own rule).
#' * `listing_cols`, one row a printed column, in order: `output_id`; `vars`
#'   (`|` between variables stacked in the column); `label` (the header, `\n`
#'   for a line break); `width` (characters); `sep` (what separates the
#'   stacked variables -- quote it, `" / "`, to keep its spaces; blank: the
#'   type's, `/`); `align` (`left` /
#'   `center` / `right`; blank: the type's); `collapse_repeats` (`TRUE`
#'   prints a value once until it changes).
#'
#' `tfl_listing_spec()` makes the definition from those two data frames (or a
#' list holding them, as a GUI keeps them; other elements are ignored) and
#' checks it.  `tfl_read_listing_spec()` reads it from a workbook -- other
#' sheets, such as tflplanner's `figures`, are ignored -- and
#' `tfl_write_listing_spec()` writes it; `tfl_write_listing_spec(tfl_listing_spec(),
#' path)` gives an empty workbook to fill in.
#'
#' @param listings The `listings` sheet (a data frame), or a list with
#'   `listings` and `listing_cols`, or a `tfl_listing_spec`.
#' @param listing_cols The `listing_cols` sheet.
#' @param check `FALSE` keeps a definition still being written (a listing
#'   with no dataset yet, a column with no variable) without refusing it.
#' @return A `tfl_listing_spec`: a list of the two sheets, all text.
#' @seealso [tfl_listing_code()] (the program), [tfl_listing()] (the pages).
#' @examples
#' spec <- tfl_listing_spec(
#'   listings = data.frame(output_id = "L-16-2-7", dataset = "ADAE",
#'                         where = "AESEV == 'SEVERE'",
#'                         sort = "USUBJID | -ASTDY", max_rows = "20"),
#'   listing_cols = data.frame(
#'     output_id = "L-16-2-7",
#'     vars  = c("USUBJID", "AEDECOD | AESEV", "ASTDY"),
#'     label = c("Subject", "Preferred term / Severity", "Study day"),
#'     width = c("12", "30", "8"),
#'     collapse_repeats = c("TRUE", NA, NA)))
#' spec
#' @export
tfl_listing_spec <- function(listings = NULL, listing_cols = NULL,
                             check = TRUE) {
  if (inherits(listings, "tfl_listing_spec")) {
    x <- unclass(listings)
  } else if (is.list(listings) && !is.data.frame(listings)) {
    x <- listings[intersect(names(listings), names(.listing_sheets))]
  } else {
    x <- list(listings = listings, listing_cols = listing_cols)
  }
  out <- lapply(names(.listing_sheets), function(s) .listing_sheet(x[[s]], s))
  names(out) <- names(.listing_sheets)
  out <- structure(out, class = "tfl_listing_spec")
  if (check) .listing_check(out)
  out
}

.listing_check <- function(x) {
  p <- .listing_problems(x)
  if (nrow(p)) {
    .spec_stop(paste(c("The listing definition is not valid:",
                       paste("  *", p$message)), collapse = "\n"), p,
               "tflspec_listing_spec_error")
  }
  invisible(x)
}

# Every problem of a listing definition, as rows (.spec_problems_keyed()'s):
# a listing's row is keyed by its report, a column's by its place (1, 2 ...)
.listing_problems <- function(x) {
  l <- x$listings
  cl <- x$listing_cols
  pr <- list(.spec_problems_empty())
  add_l <- function(i, field, message) {
    pr[[length(pr) + 1L]] <<- .spec_problem(message, "listings",
                                            l$output_id[i], "", field)
  }
  add_c <- function(i, field, message) {
    n <- sum(cl$output_id[seq_len(i)] %in% cl$output_id[i])
    pr[[length(pr) + 1L]] <<- .spec_problem(message, "listing_cols",
                                            cl$output_id[i], as.character(n), field)
  }
  who <- function(id) if (is.na(id)) "a listing with no output_id" else
    paste("listing", id)
  if (any(is.na(l$output_id))) {
    add_l(which(is.na(l$output_id))[1L], "output_id", "`listings`: a row has no output_id")
  }
  dup <- unique(l$output_id[!is.na(l$output_id) & duplicated(l$output_id)])
  if (length(dup)) {
    add_l(which(!is.na(l$output_id) & duplicated(l$output_id))[1L], "output_id", sprintf("`listings`: output_id repeated: %s",
                          paste(dup, collapse = ", ")))
  }
  for (i in seq_len(nrow(l))) {
    r <- l[i, ]
    r$data <- r$data %||% NA_character_
    r$population_id <- r$population_id %||% NA_character_
    if (is.na(r$dataset) && is.na(r$data)) add_l(i, "dataset", sprintf("%s: no `dataset`", who(r$output_id)))
    if (!is.na(r$data)) {
      both <- .data_both(r$data, r$dataset, r$population_id, c("dataset", "population_id"))
      if (length(both)) add_l(i, "data", sprintf("%s: a listing %s", who(r$output_id), .data_both_text(both)))
      if (!.adata_name_ok(r$data)) {
        add_l(i, "data", sprintf("%s: `data` is the data_id of an analysis data, not %s",
                                 who(r$output_id), r$data))
      }
    }
    if (!is.na(r$where) &&
        inherits(try(str2lang(r$where), silent = TRUE), "try-error")) {
      add_l(i, "where", sprintf("%s: `where` is not R code: %s", who(r$output_id),
                            r$where))
    }
    bad <- .split_bar(r$sort)
    bad <- bad[!grepl("^-?[.A-Za-z][.A-Za-z0-9_]*$", bad)]
    if (length(bad)) {
      add_l(i, "sort", sprintf("%s: `sort` takes variable names (- for descending): %s",
                            who(r$output_id), paste(bad, collapse = ", ")))
    }
    if (!is.na(r$max_rows) && !grepl("^[1-9][0-9]*$", r$max_rows)) {
      add_l(i, "max_rows", sprintf("%s: `max_rows` is not a whole number: %s",
                            who(r$output_id), r$max_rows))
    }
    if (!is.na(r$blank_row) && !toupper(r$blank_row) %in% c("TRUE", "FALSE")) {
      add_l(i, "blank_row", sprintf("%s: `blank_row` is TRUE or FALSE, not %s",
                            who(r$output_id), r$blank_row))
    }
    if (!is.na(r$wrap) && !grepl("^([A-Za-z.][A-Za-z0-9.]*::)?[A-Za-z.][A-Za-z0-9._]*$",
                                 r$wrap)) {
      add_l(i, "wrap", sprintf("%s: `wrap` is the name of an R function, not %s",
                            who(r$output_id), r$wrap))
    }
    if (!is.na(r$output_id) && !r$output_id %in% cl$output_id) {
      add_l(i, "", sprintf("%s: no columns in `listing_cols`", who(r$output_id)))
    }
  }
  orphan <- setdiff(stats::na.omit(cl$output_id), l$output_id)
  if (length(orphan)) {
    add_c(which(cl$output_id %in% orphan)[1L], "output_id", sprintf("`listing_cols`: output_id not in `listings`: %s",
                          paste(orphan, collapse = ", ")))
  }
  if (any(is.na(cl$output_id))) {
    add_c(which(is.na(cl$output_id))[1L], "output_id", "`listing_cols`: a row has no output_id")
  }
  for (i in seq_len(nrow(cl))) {
    r <- cl[i, ]
    at <- sprintf("%s, column %d", who(r$output_id),
                  sum(cl$output_id[seq_len(i)] %in% r$output_id))
    if (!length(.split_bar(r$vars))) add_c(i, "vars", sprintf("%s: no `vars`", at))
    if (!is.na(r$width) &&
        (is.na(suppressWarnings(as.numeric(r$width))) ||
         as.numeric(r$width) <= 0)) {
      add_c(i, "width", sprintf("%s: `width` is not a positive number: %s", at,
                            r$width))
    }
    if (!is.na(r$align) && !r$align %in% c("left", "center", "right")) {
      add_c(i, "align", sprintf("%s: `align` is left, center or right, not %s",
                            at, r$align))
    }
    if (!is.na(r$collapse_repeats) &&
        !toupper(r$collapse_repeats) %in% c("TRUE", "FALSE")) {
      add_c(i, "collapse_repeats", sprintf("%s: `collapse_repeats` is TRUE or FALSE, not %s",
                            at, r$collapse_repeats))
    }
  }
  p <- do.call(rbind, pr)
  rownames(p) <- NULL
  p
}

#' @rdname tfl_listing_spec
#' @param path The workbook (`.xlsx`).
#' @param output_id Only these listings; `NULL` for all.
#' @export
tfl_read_listing_spec <- function(path, output_id = NULL, check = TRUE) {
  if (!file.exists(path)) .stop_no_file(path, "tfl_read_listing_spec")
  sheets <- readxl::excel_sheets(path)
  if (!"listings" %in% sheets) {
    .ard_stop(sprintf("%s has no `listings` sheet.", path))
  }
  x <- lapply(names(.listing_sheets), function(s) {
    if (!s %in% sheets) return(NULL)
    d <- .xlsx_text(path, s)
    bad <- setdiff(names(d), c(.listing_sheets[[s]], "note"))
    if (length(bad)) {
      .ard_stop("Sheet `", s, "` has columns it does not read: ",
                paste(bad, collapse = ", "))
    }
    d
  })
  names(x) <- names(.listing_sheets)
  spec <- tfl_listing_spec(x, check = FALSE)
  if (!is.null(output_id)) {
    miss <- setdiff(output_id, spec$listings$output_id)
    if (length(miss)) {
      .ard_stop(sprintf("No listing %s in %s.", paste(miss, collapse = ", "),
                        path))
    }
    spec$listings <- spec$listings[spec$listings$output_id %in% output_id, ,
                                   drop = FALSE]
    spec$listing_cols <- spec$listing_cols[
      spec$listing_cols$output_id %in% output_id, , drop = FALSE]
  }
  if (check) .listing_check(spec)
  spec
}

#' @rdname tfl_listing_spec
#' @param spec A `tfl_listing_spec`.
#' @return `tfl_write_listing_spec()`: `path`, invisibly.
#' @export
tfl_write_listing_spec <- function(spec, path) {
  spec <- tfl_listing_spec(spec, check = FALSE)
  .write_spec_book(unclass(spec)[names(.listing_sheets)], path)
}

#' @export
print.tfl_listing_spec <- function(x, ...) {
  l <- x$listings
  cat("<tfl_listing_spec> ", nrow(l), " listing", if (nrow(l) != 1L) "s",
      "\n", sep = "")
  for (i in seq_len(nrow(l))) {
    n <- sum(x$listing_cols$output_id %in% l$output_id[i])
    cat(sprintf("  %-12s %s%s, %d column%s%s\n", l$output_id[i],
                if (is.na(l$dataset[i])) "(no dataset)" else l$dataset[i],
                if (is.na(l$where[i])) "" else paste0(" where ", l$where[i]),
                n, if (n != 1L) "s" else "",
                if (is.na(l$max_rows[i])) "" else
                  paste0(", ", l$max_rows[i], " rows a page")))
  }
  invisible(x)
}

# one listing of a definition (or of the workbook at `spec`)
.listing_one <- function(spec, output_id, fn = "tfl_listing") {
  spec <- .as_spec(spec, "listing", fn, output_id = output_id)
  ids <- spec$listings$output_id
  if (is.null(output_id)) {
    if (length(ids) != 1L) {
      .ard_stop(sprintf("The definition has %d listings; say which with `output_id` (%s).",
                        length(ids), paste(ids, collapse = ", ")))
    }
    output_id <- ids
  }
  if (length(output_id) != 1L || !output_id %in% ids) {
    .ard_stop(sprintf("No listing %s in the definition (it has %s).",
                      paste(output_id, collapse = ", "),
                      if (length(ids)) paste(ids, collapse = ", ") else "none"))
  }
  list(listing = spec$listings[match(output_id, ids), , drop = FALSE],
       cols = spec$listing_cols[spec$listing_cols$output_id %in% output_id, ,
                                drop = FALSE],
       font = .listing_font_size(spec, output_id))
}

# A listing's font size in half-points: the style sheet's
# font_size_half_points of the listing (or the study's row), else the report
# sheet's table_font_size_half_points; NULL when neither says one
.listing_font_size <- function(spec, output_id) {
  pick <- function(d, col) {
    if (is.null(d) || !NROW(d) || !col %in% names(d)) return(NULL)
    id <- d$output_id %||% rep(NA_character_, nrow(d))
    v <- as.character(d[[col]])
    x <- c(v[!is.na(id) & id == output_id], v[is.na(id) | !nzchar(id)])
    x <- x[!is.na(x) & nzchar(x)]
    n <- if (length(x)) suppressWarnings(as.integer(x[1L]))
    if (length(n) && !is.na(n)) n
  }
  pick(spec$style, "font_size_half_points") %||%
    pick(spec$report, "table_font_size_half_points")
}

# ---- the program -----------------------------------------------------------

#' The code that makes a listing from its definition
#'
#' Writes the part of a listing program that reads the data, subsets,
#' reworks and sorts it, and lays it out:
#' `content <- as_rtftables(data, listing = lst)`.  The program's setup
#' (`library(rtfreporter)`) and its report are the caller's.
#'
#' @param spec A [tfl_listing_spec()], or the path of its workbook.
#' @param output_id The listing; may be left out when the definition has one.
#' @param datasets The data catalog (see [tfl_read_data_code()]); `NULL`:
#'   `ard`'s.
#' @param rework Code run on `data` before it is sorted, or `NULL`.  One
#'   expression is written as it is; code of several runs in a scope of its
#'   own, `data <- local({ ...; data })`, so only `data` comes out of it.
#' @param type The listing type when the listing's `type` is blank (one of
#'   rtfreporter's `listing_spec()` types).
#' @param codelists The reports' code lists (a table definition's
#'   `codelists` sheet, or a data frame with `output_id`, `variable`,
#'   `value`, `label`, `order`): the listing's rows are put on its data
#'   after its condition (`cl_<variable>` and `set_levels()`, see
#'   [tfl_helpers_code()]) -- each column of its records that has a list
#'   (shown, sorted by, or one a column across or a row of a table of the
#'   records is made from) a factor in its list's order (it sorts so), its
#'   values as the list has them; a list of a column the records do not
#'   have changes nothing.  Before them the arms are put in their numeric order by
#'   `order_levels()` (`TRT01A` by `TRT01AN`; a list wins), so a sort on
#'   an arm sorts so.  The columns are factors of the codes, in the list's
#'   order (for sorting); a label, when the display needs one, goes in the
#'   listing's `rework` code, e.g. `SEX = unname(cl_sex[as.character(SEX)])`.
#' @param part `"all"` (the whole of it), `"data"` (the data, up to its
#'   order: what a report's content step of its own code reads as `data`)
#'   or `"content"` (the listing laid out from a `data` made before -- by a
#'   report's data step of its own code: its code lists, its order, its
#'   columns).
#' @param ard The ARD definition ([tfl_ard_spec()]), for a listing that
#'   reads an analysis data (`data`, a data_id of its report's
#'   `analysis_data`) or keeps the subjects of an analysis set
#'   (`population_id`): the program starts with their part of the ARD
#'   program ([tfl_ard_code()]'s `part = "data"`), and lists the data it
#'   makes.
#' @return The code, one element per line; `NULL` when the listing names no
#'   dataset yet (`part = "content"`: no columns yet).
#' @seealso [tfl_listing()] for the pages themselves.
#' @export
tfl_listing_code <- function(spec, output_id = NULL, datasets = NULL,
                             rework = NULL, type = "multiline",
                             codelists = NULL,
                             part = c("all", "data", "content"), ard = NULL) {
  part <- match.arg(part)
  x <- .listing_one(spec, output_id, "tfl_listing_code")
  l <- x$listing
  cols <- x$cols
  l_data <- l$data %||% NA_character_
  l_pop <- l$population_id %||% NA_character_
  if (identical(part, "content")) {
    if (!nrow(cols)) return(NULL)
  } else if (is.na(l$dataset) && is.na(l_data)) return(NULL)
  if (!is.null(ard)) ard <- .as_spec(ard, "ard", "tfl_listing_code")
  datasets <- datasets %||% ard$datasets
  # an analysis data, or the subjects of an analysis set: the ARD
  # program's data part makes them (R/ard_code.R)
  own <- !is.na(l_data) || !is.na(l_pop)
  if (own && is.null(ard) && !identical(part, "content")) {
    .ard_stop(sprintf(paste("Listing %s reads %s: give the ARD definition",
                            "(`ard`), which defines it."), l$output_id,
                      if (!is.na(l_data)) paste("analysis data", l_data) else
                        paste("the subjects of", l_pop)))
  }
  # the data part of the ARD program (R/ard_code.R): the datasets, the analysis
  # set (the object <dataset>_sub), the analysis data
  made <- if (own && !identical(part, "content")) {
    .ard_data_part(ard, l$output_id, data = if (!is.na(l_data)) l_data else character(),
                   population_id = if (is.na(l_data)) l_pop,
                   dataset = if (is.na(l_data)) l$dataset)
  }
  obj <- if (!is.na(l_data)) l_data else .r_name(l$dataset)
  join <- NULL
  if (is.na(l_data) && !is.na(l_pop)) {
    pop_ds <- ard$populations$dataset[ard$populations$population_id %in% l_pop][1L]
    # (the set's object as the data part names it; the dataset itself when the
    # set has no condition)
    pop <- unname(attr(made, "renamed")[paste0("pop_", .r_name(l_pop))])
    if (!length(pop) || is.na(pop)) pop <- .r_name(pop_ds)
    if (identical(pop_ds, l$dataset)) obj <- pop else
      join <- .subjects_join(pop, .subject_key(ard))
  }
  col_code <- vapply(seq_len(nrow(cols)), function(i) {
    c <- cols[i, ]
    v <- .split_bar(c$vars)
    vv <- if (length(v) == 1L) encodeString(v, quote = "\"") else
      sprintf("c(%s)", paste(encodeString(v, quote = "\""), collapse = ", "))
    a <- c(vv,
           if (!is.na(c$width)) paste("width =", c$width),
           if (!is.na(c$label)) paste("label =", .r_label(c$label)),
           if (!is.na(c$sep)) paste("sep =", .r_label(.ard_spec_unquote(c$sep))),
           if (!is.na(c$align)) paste("align =", encodeString(c$align, quote = "\"")),
           if (identical(toupper(c$collapse_repeats), "TRUE"))
             "collapse_repeats = TRUE")
    sprintf("listing_col(%s)", paste(a, collapse = ", "))
  }, "")
  type <- if (is.na(l$type)) type else l$type
  # its code lists: every column of its records with one (not only the
  # columns it shows or sorts by: a table of the records makes its columns
  # across and its rows of others), as the ARD's analyses have them
  lv <- .codelist_levels(codelists, l$output_id)
  # the records its condition keeps, its code lists, its order -- in one
  # statement; a rework (code of its own) before the order
  sort <- .r_sort(l$sort)
  # dates as they print: a column of dates becomes its text
  dates <- paste0("dplyr::mutate(dplyr::across(dplyr::where(~ inherits(.x, c(",
                  "\"Date\", \"POSIXt\"", "))), format))")
  steps <- c(join, if (!is.na(l$where)) sprintf("dplyr::filter(%s)", l$where),
             if (length(lv)) .levels_call(lv),
             if (is.null(rework)) c(sort, dates))
  # the columns it prints: listing_spec(list(listing_col(...), ...), type =)
  spec <- .cl("listing_spec", c(
    list(.cl("list", lapply(col_code, .step_cl))),
    list(type = encodeString(type, quote = "\"")),
    if (!is.na(l$blank_row)) list(blank_row = toupper(l$blank_row)),
    if (!is.na(l$wrap)) list(wrap = as.character(l$wrap)),
    if (!is.na(l$align %||% NA)) list(align = encodeString(l$align, quote = "\"")),
    if (!is.na(l$record %||% NA)) list(record = .listing_record_code(l$record))))
  lay_out <- c(
    "",
    paste("lst <-", .lay(spec, lead = 7L)),
    sprintf("content <- as_rtftables(data, listing = lst%s%s)",
            if (!is.na(l$max_rows)) paste0(", max_rows = ", l$max_rows) else
              "",
            if (!is.null(x$font)) paste0(", font_size_half_points = ", x$font, "L") else ""))
  # on a `data` made before (a data step of the report's own code): its
  # code lists, its order and its dates, then laid out
  if (identical(part, "content")) {
    return(c(if (length(lv)) .codelists_head(lv),
             "# its order; dates as they print",
             .make_code("data", "data", c(if (length(lv)) .levels_call(lv), sort, dates)),
             lay_out) |>
             .drop_attached_ns())
  }
  # the datasets the rework reads besides it (ADSL: the subjects a
  # template's subset keeps)
  syms <- if (!is.null(rework)) tryCatch(all.names(parse(text = rework, keep.source = FALSE)),
                                         error = function(e) character())
  also <- setdiff(datasets$dataset[.r_name(datasets$dataset) %in% syms], l$dataset)
  # a listing that reads a dataset itself: the arms in their numeric order
  # (TRT01A by TRT01AN: order_levels(), a study helper) before the code
  # lists and the sort; the arm of a records data with no number of its own
  # by ADSL's, when ADSL is read too.  (An own data went through it in the
  # ARD program's data part.)
  if (!own) {
    subj_ds <- .subject_data()
    from <- if (toupper(l$dataset) != subj_ds && subj_ds %in% toupper(also)) .r_name(subj_ds)
    steps <- c(.order_levels_step(NULL, from), steps)
  }
  # one section, `# ---- data ----`: the datasets, the analysis set, the
  # records; the program's own reads (without the study's setup) before it
  read <- if (own) {
    also <- setdiff(also, ard$datasets$dataset[.r_name(ard$datasets$dataset) %in%
                                                 sub(" <-.*", "", made)])
    c(made, "", if (length(also)) paste0("# also: ", paste(also, collapse = ", "), " (data catalog)"))
  } else {
    meta <- ard$adam_meta
    inputs <- c(tfl_read_data_code(datasets, l$dataset, meta),
                unlist(lapply(also, function(d) tfl_read_data_code(datasets, d, meta))))
    ds_read <- c(l$dataset, also)
    also <- character()
    c(if (length(inputs)) c(.adam_meta_block(meta, ds_read), "# ---- input data ----", inputs, ""),
      "# ---- data ----")
  }
  c(if (length(lv)) .codelists_head(lv),
    read,
    unlist(lapply(also, function(d) tfl_read_data_code(datasets, d))),
    if (is.null(rework)) "# its records, in its order; dates as they print",
    .make_code("data", obj, steps),
    if (!is.null(rework)) c("", "# rework", .content_steps_code(rework), "",
                            "# in its order; dates as they print",
                            .make_code("data", "data", c(sort, dates))),
    if (identical(part, "all")) lay_out) |>
    .drop_attached_ns()
}

# ---- the pages -------------------------------------------------------------

#' A listing's pages from its definition
#'
#' What the program [tfl_listing_code()] writes does, done on data in hand:
#' keep the rows `where` says, sort them, print dates as text, and lay them
#' out with rtfreporter's `listing_spec()` / `as_rtftables()`.  The pages go
#' to [tfl_report()] or `rtf_tables()` like a table's.
#'
#' The data comes first, as in [tfl_table_plan()], so a listing can be
#' piped from its data.  (Before 0.0.24.9015 the spec came first; a call in
#' that order stops, saying so.)
#'
#' @param data The listing's dataset (already read, and reworked if it
#'   needs to be).
#' @inheritParams tfl_listing_code
#' @return A list of `rtftable` pages.
#' @examples
#' spec <- tfl_listing_spec(
#'   listings = data.frame(output_id = "L-1", dataset = "ADSL",
#'                         sort = "-AGE", max_rows = "10"),
#'   listing_cols = data.frame(output_id = "L-1",
#'                             vars = c("USUBJID", "AGE | SEX"),
#'                             label = c("Subject", "Age / Sex")))
#' adsl <- data.frame(USUBJID = sprintf("S-%02d", 1:12),
#'                    AGE = 40 + 1:12, SEX = rep(c("F", "M"), 6))
#' pages <- tfl_listing(adsl, spec)
#' length(pages)
#' @export
tfl_listing <- function(data, spec, output_id = NULL, type = "multiline") {
  # the order before 0.0.24.9015 was (spec, data): say so, not a puzzle
  if (inherits(data, "tfl_listing_spec") ||
      (is.data.frame(spec) && !is.data.frame(data))) {
    .ard_stop(paste0(
      "tfl_listing(): the order of the arguments changed: ",
      "tfl_listing(data, spec).\n  The data comes first, as in ",
      "tfl_table_plan(data, spec)."))
  }
  x <- .listing_one(spec, output_id, "tfl_listing")
  l <- x$listing
  cols <- x$cols
  data <- as.data.frame(data, stringsAsFactors = FALSE)
  if (!is.na(l$where)) {
    keep <- eval(str2lang(l$where), data, parent.frame())
    data <- data[!is.na(keep) & keep, , drop = FALSE]
  }
  s <- .split_bar(l$sort)
  if (length(s)) {
    keys <- lapply(s, function(k) {
      desc <- startsWith(k, "-")
      v <- sub("^-", "", k)
      if (!v %in% names(data)) {
        .ard_stop(sprintf("Listing %s sorts by %s, which the data has not.",
                          l$output_id, v))
      }
      if (desc) -xtfrm(data[[v]]) else data[[v]]
    })
    data <- data[do.call(order, unname(keys)), , drop = FALSE]
  }
  data[] <- lapply(data, function(v)
    if (inherits(v, c("Date", "POSIXt"))) format(v) else v)
  lcols <- lapply(seq_len(nrow(cols)), function(i) {
    c <- cols[i, ]
    a <- list(.split_bar(c$vars))
    if (!is.na(c$width)) a$width <- as.numeric(c$width)
    if (!is.na(c$label)) a$label <- .listing_label(c$label)
    if (!is.na(c$sep)) a$sep <- .listing_label(.ard_spec_unquote(c$sep))
    if (!is.na(c$align)) a$align <- c$align
    if (identical(toupper(c$collapse_repeats), "TRUE")) a$collapse_repeats <- TRUE
    do.call(rtfreporter::listing_col, a)
  })
  la <- list(lcols, type = if (is.na(l$type)) type else l$type)
  if (!is.na(l$blank_row)) la$blank_row <- toupper(l$blank_row) == "TRUE"
  if (!is.na(l$wrap)) {
    la$wrap <- eval(str2lang(l$wrap), parent.frame())
  }
  if (!is.na(l$align %||% NA)) la$align <- l$align
  if (!is.na(l$record %||% NA)) la$record <- .listing_record_value(l$record)
  lst <- do.call(rtfreporter::listing_spec, la)
  args <- list(data, listing = lst)
  if (!is.na(l$max_rows)) args$max_rows <- as.numeric(l$max_rows)
  do.call(rtfreporter::as_rtftables, args)
}

# A listing's `record` cell (listing_spec(record = )): TRUE / FALSE, or the
# hidden record column's name
.listing_record_value <- function(x) {
  v <- toupper(trimws(x))
  if (v %in% c("TRUE", "FALSE")) v == "TRUE" else trimws(x)
}
.listing_record_code <- function(x) {
  v <- .listing_record_value(x)
  if (is.logical(v)) toupper(as.character(v)) else encodeString(v, quote = "\"")
}
