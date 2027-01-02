# ============================================================================
#  The study's ARD from its definition (ARD spec)
# ----------------------------------------------------------------------------
#  Moved from tflplanner (R/ard_spec.R) so the definition -> code -> ARD
#  engine works without the GUI.  tflplanner keeps what belongs to a study
#  folder: editing the rows, saving the programs, running them, the status.
#
# A study's analyses are rows: which data, which population, which subset,
# grouped by what, which variables, which method and statistics.  Each row
# becomes one cards / cardx call; every result is tagged with the ids that
# trace it -- output_id, analysis_id, population_id.  Each report's ARD is
# saved to its own file (output/ard/report/<id>.rds); the study ARD is
# those files collected (collect_ard(): output/ard/ard.rds).
#
# The workbook is turned into R code (tfl_ard_code()) and the ARD is made by
# running that code (tfl_build_ard()), so the code a programmer can read, keep
# and rerun is exactly what made the ARD.
#
#   study        key / value: id (the subject key, USUBJID), output (where
#                the ARD goes)
#   datasets     dataset, path, then             the analysis data
#   populations  population_id, dataset, where,  analysis sets (and the
#                derive, label                   denominators; `label`: the
#                                                text a header prints)
#   records      record_id, dataset, where,      named sets of records (CDISC
#                label, any_label                ARS data subsets): an analysis
#                                                names one in `records` for its
#                                                dataset and condition;
#                                                `any_label` the "any" row of
#                                                a hierarchy of them
#   objects      output_id, object_id, code,     named values: `object_id <-
#                label                           code` at the program's top
#                                                (a report's, or the study's
#                                                when output_id is blank),
#                                                named by a denominator, an
#                                                argument, a condition
#   analyses     output_id, analysis_id, parent, method, dataset,
#                population_id, where, by, variables, statistics, formats,
#                args, code
#
# The concepts are those of CDISC ARS (analysis set, data subset, grouping,
# method), so an tfl_ard_spec can later be written as ARS metadata.

.ard_spec_sheets <- list(
  study = c("key", "value"),
  datasets = c("dataset", "level", "path", "then"),
  populations = c("population_id", "dataset", "where", "derive", "label"),
  records = c("record_id", "dataset", "where", "label", "any_label"),
  objects = c("output_id", "object_id", "code", "label"),
  # condition-defined groups (the ARS's grouping factors): a row a level
  groups = c("group_id", "label", "level", "where"),
  analysis_data = c("output_id", "data_id", "from", "population_id", "subjects_in",
                    "subjects_by", "where", "add", "derive", "arrange", "keep", "distinct", "code", "then",
                    "join", "levels", "new_id"),
  analyses = c("output_id", "analysis_id", "parent", "label", "method",
               "data", "dataset", "records",
               "population_id", "where", "by", "overall", "strata", "groups", "variables",
               "optional", "statistics", "denominator", "formats", "args", "post",
               "code", "purpose", "reason",
               # a template's item: its type, the params its condition rows
               # give, its own columns and how its analyses are named
               "type", "params", "derive", "levels", "missing_row", "missing_label", "missing_under",
               "analysis_per",
               # the item's R name (blank: .ard_<id>) and its input object
               # (the pipe: `name <- from |> method(...)`; blank: its data)
               "name", "from"),
  # an item's condition rows (an item with params): a row a run, in `row`
  # order; then a column a param, the items' params together (a cell blank
  # where an item has no such param), and row_analysis_id, a row's own id
  conditions = c("output_id", "analysis_id", "row"),
  # an item's several calls (ards:): a row a call, its keys (by, variables,
  # ...) as columns; each call is the item's analysis_id.  `by` is there in
  # a blank spec too (tfl_sheets_from_yaml() writes it); it is a key of the
  # call like the others (.ard_ards_own: the sheet's own columns)
  ards = c("output_id", "analysis_id", "row", "by"))
.ard_ards_own <- c("output_id", "analysis_id", "row")

# The sheets whose columns are not fixed: their keys first, then a column a
# param (conditions) or a key of a call (ards)
.ard_open_sheets <- c("conditions", "ards")

# An item's condition rows from the conditions sheet `cs`: a data frame of
# its params in row order (a param a row does not give NA), and
# analysis_id when a row gives its own (row_analysis_id) and data when a
# row runs on a data row of its own (SR0944); NULL for none.
# A key with a value that is not one of the item's params stops.
.item_cond_rows <- function(cs, output_id, analysis_id, params, rows = NULL) {
  if (!is.data.frame(cs) || !nrow(cs)) return(NULL)
  # (`rows`: the rows of the item, looked up by the caller, .item_rows_of())
  d <- if (!is.null(rows)) cs[rows, , drop = FALSE] else
    cs[cs$output_id %in% output_id & cs$analysis_id %in% analysis_id, , drop = FALSE]
  if (!nrow(d)) return(NULL)
  d <- d[order(suppressWarnings(as.integer(d$row))), , drop = FALSE]
  given <- function(v) !is.na(v) & nzchar(trimws(as.character(v)))
  keys <- setdiff(names(d), c(.ard_spec_sheets$conditions, "row_analysis_id", "note"))
  used <- keys[vapply(keys, function(k) any(given(d[[k]])), NA)]
  # (data: the data row a row runs on instead of the item's, SR0944)
  bad <- setdiff(used, c(params, "data"))
  if (length(bad)) {
    stop(sprintf("conditions of %s (report %s): %s %s not one of its params (%s).",
                 analysis_id, output_id, paste(bad, collapse = ", "),
                 if (length(bad) > 1L) "are" else "is",
                 if (length(params)) paste(params, collapse = ", ") else "none"),
         call. = FALSE)
  }
  out <- data.frame(row.names = seq_len(nrow(d)))
  for (p in params) {
    out[[p]] <- if (p %in% names(d)) as.character(d[[p]]) else rep(NA_character_, nrow(d))
  }
  own <- d$row_analysis_id
  if (!is.null(own) && any(given(own))) out$analysis_id <- as.character(own)
  if (!is.null(d$data) && any(given(d$data))) out$data <- as.character(d$data)
  out
}

# An item's calls from the ards sheet: a list, a call a list of its cells
# (by, variables, ...: text as on the sheet), in row order; NULL for none
.item_ards_rows <- function(as, output_id, analysis_id, rows = NULL) {
  if (!is.data.frame(as) || !nrow(as)) return(NULL)
  d <- if (!is.null(rows)) as[rows, , drop = FALSE] else
    as[as$output_id %in% output_id & as$analysis_id %in% analysis_id, , drop = FALSE]
  if (!nrow(d)) return(NULL)
  d <- d[order(suppressWarnings(as.integer(d$row))), , drop = FALSE]
  keys <- setdiff(names(d), c(.ard_ards_own, "note"))
  lapply(seq_len(nrow(d)), function(k) {
    v <- vapply(keys, function(c) as.character(d[[c]][k]), "")
    as.list(v[!is.na(v) & nzchar(trimws(v))])
  })
}

# The rows of a sheet `d` of each item (`output_id`, `analysis_id`, as
# vectors): a list, one integer vector a pair, the rows in the sheet's
# order -- what `d$output_id %in% o & d$analysis_id %in% a` selects for
# one pair (an NA id matches an NA), looked up once for every item
# (tflspec#1392: one item's rows were found by a pass over the whole sheet,
# for every item of the study)
.item_rows_of <- function(d, output_id, analysis_id) {
  if (is.null(d$output_id) || is.null(d$analysis_id) || is.null(output_id) || is.null(analysis_id)) {
    return(NULL)
  }
  k <- function(o, a) paste(ifelse(is.na(o), "\r<NA>", o), ifelse(is.na(a), "\r<NA>", a), sep = "\n")
  at <- split(seq_len(nrow(d)), factor(k(as.character(d$output_id), as.character(d$analysis_id))))
  lapply(k(as.character(output_id), as.character(analysis_id)), function(x) at[[x]] %||% integer())
}

.split_bar <- function(x) {
  if (is.null(x) || is.na(x) || !nzchar(x)) return(character())
  # the same cells come back many times in a review of many reports
  hit <- .split_bar_memo[[x]]
  if (!is.null(hit)) return(hit)
  out <- if (!nzchar(trimws(x))) character() else .split_bar_top(x)
  if (length(.split_bar_memo) > 20000L) rm(list = ls(.split_bar_memo), envir = .split_bar_memo)
  .split_bar_memo[[x]] <- out
  out
}
.split_bar_memo <- new.env(hash = TRUE, parent = emptyenv())

# The pieces of a cell at its `|`s: those outside parentheses, brackets,
# braces and quotes, and not R's `||` -- a derive's `ifelse(is.na(X) | X
# != "Y", ...)` is one piece
.split_bar_top <- function(x) {
  ch <- strsplit(x, "", fixed = TRUE)[[1L]]
  n <- length(ch)
  depth <- 0L
  quote <- ""
  cut <- integer()
  i <- 1L
  while (i <= n) {
    c <- ch[i]
    if (nzchar(quote)) {
      if (c == "\\") i <- i + 1L else if (c == quote) quote <- ""
    } else if (c %in% c("\"", "'", "`")) {
      quote <- c
    } else if (c %in% c("(", "[", "{")) {
      depth <- depth + 1L
    } else if (c %in% c(")", "]", "}")) {
      depth <- max(0L, depth - 1L)
    } else if (c == "|" && depth == 0L) {
      if (i < n && ch[i + 1L] == "|") i <- i + 1L else cut <- c(cut, i)
    }
    i <- i + 1L
  }
  from <- c(1L, cut + 1L)
  to <- c(cut - 1L, n)
  out <- trimws(vapply(seq_along(from), function(k)
    if (to[k] >= from[k]) paste(ch[from[k]:to[k]], collapse = "") else "", ""))
  out
}

# A yes / no cell: TRUE, FALSE, or NA (blank, or not one of the words)
.ard_yes <- function(x) {
  if (is.null(x) || is.na(x) || !nzchar(trimws(x))) return(NA)
  v <- toupper(trimws(x))
  if (v %in% c("TRUE", "YES", "Y", "1")) return(TRUE)
  if (v %in% c("FALSE", "NO", "N", "0")) return(FALSE)
  NA
}

# The names of the arguments an analysis's `args` gives: `args` read as the
# arguments of a call, so neither spacing nor an argument of a nested call
# (`.f = function(df) ard(df, by = X)`) misleads it.
.args_given <- function(args) {
  nm <- names(.args_list(args))
  if (is.null(nm)) character() else nm[nzchar(nm)]
}

# `args` as a list of its arguments (unevaluated), named as given
.args_list <- function(args) {
  if (is.null(args) || is.na(args) || !nzchar(trimws(args))) return(list())
  as.list(str2lang(paste0("f(", args, "\n)")))[-1L]
}

# Why `args` does not read as the arguments of a call, or NULL
.args_problem <- function(args) {
  if (is.na(args) || !nzchar(trimws(args))) return(NULL)
  tryCatch({
    str2lang(paste0("f(", args, "\n)"))
    NULL
  }, error = function(e) conditionMessage(e))
}

# The catalog row of a method: its keyword (`categorical`), or the
# function a keyword calls (`cards::ard_tabulate`) -- the same analysis
# either way, with the keyword's statistics, defaults and formats.  NA for a
# function the catalog does not know (a study's own, another cards one).
.method_key <- function(m, keys) {
  k <- match(m, keys$method)
  if (is.na(k)) k <- match(m, keys$call)
  k
}

# How the analysis data goes into a method's call: `data` first, as cards
# and cardx functions take it; nothing when the function's first argument
# is given in `args` and it has no `data` argument (a fitted model:
# cardx::ard_car_anova(x = lm(..., data = data))).  A function that cannot
# be looked up (its package not installed) takes `data` first.
.data_arg <- function(fn, has) {
  f <- .fn_lookup(fn)
  if (!is.function(f)) return("data")
  fm <- names(formals(f))
  if ("data" %in% fm || !length(fm)) return("data")
  if (fm[1L] != "..." && has(fm[1L])) return(NULL)
  "data"
}

.data_label_gone <- paste0("`label` is no longer a column of the analysis_data sheet ",
                           "(the data_id names it); delete the column.")

# An analysis_data row has no label (its data_id names it): a `label` column
# that is empty is dropped (the sheet has no such column), a value in it stops
.adata_label_check <- function(d) {
  if (!"label" %in% names(d)) return(invisible())
  v <- trimws(as.character(d[["label"]]))
  hit <- which(!is.na(v) & nzchar(v))
  if (!length(hit)) return(invisible())
  i <- hit[1L]
  id <- if ("data_id" %in% names(d)) as.character(d[["data_id"]][i]) else
    if ("id" %in% names(d)) as.character(d[["id"]][i]) else NA_character_
  rep_id <- if ("output_id" %in% names(d)) as.character(d[["output_id"]][i]) else NA_character_
  stop(if (!is.na(rep_id)) paste0(rep_id, ": "), "data row `", id, "`: ",
       .data_label_gone, call. = FALSE)
}

.normalize_ard_sheet <- function(d, sheet) {
  cols <- .ard_spec_sheets[[sheet]]
  d <- as.data.frame(d, stringsAsFactors = FALSE)
  if (identical(sheet, "analysis_data")) .adata_label_check(d)
  # (a dataset's `derive` ended: an empty column is dropped, a value in it stops)
  if (identical(sheet, "datasets")) for (ds in d$dataset[!is.na(d[["derive"]]) & nzchar(trimws(d[["derive"]]))]) {
    .old_form_stop("datasets_derive", paste("datasets", ds), was = "its `derive`")
  }
  # (a conditions or ards sheet: its params' or keys' columns after its own)
  if (sheet %in% .ard_open_sheets) cols <- c(cols, setdiff(names(d), c(cols, "note")))
  out <- lapply(cols, function(c) {
    v <- if (c %in% names(d)) as.character(d[[c]]) else
      rep(NA_character_, nrow(d))
    v <- trimws(v)
    v[!is.na(v) & !nzchar(v)] <- NA
    v
  })
  out <- as.data.frame(stats::setNames(out, cols), stringsAsFactors = FALSE)
  out <- out[rowSums(!is.na(out)) > 0, , drop = FALSE]
  rownames(out) <- NULL
  out
}

# A line break in a cell as "\n".  openxlsx on Windows writes "\n" as
# "\r\n" (its XML goes out in text mode), so each write would add a "\r".
.xlsx_lf <- function(d) {
  for (j in seq_along(d)) {
    if (is.character(d[[j]])) d[[j]] <- gsub("\r\n", "\n", d[[j]],
                                             fixed = TRUE)
  }
  d
}

#' Make and check an ARD definition
#'
#' The study's ARD definition from its sheets (data frames), checked.
#'
#' @param x A list of the sheets (data frames): `study`, `datasets`,
#'   `populations` and `analyses`, and, when used, `records`, `objects`,
#'   `groups`, `analysis_data`, `conditions` and `ards`.
#'   [tfl_ard_spec_template()] shows their columns.
#' @param statistics,methods The catalogs ([tfl_ard_statistics()],
#'   [tfl_ard_methods()]) to use instead of the current ones: a data frame,
#'   or the path of its part file (`ard_statistics.yml`, `ard_methods.yml`:
#'   [tfl_read_ard_methods()]), the whole catalog.
#' @section Problems: `tfl_ard_spec()` stops with every problem it finds,
#'   one line each; the condition (class `tflspec_spec_error`) carries them
#'   as rows too, `cnd$problems`: `output_id`, `sheet`, `row` (the row's key:
#'   the `analysis_id`, the `data_id`, the `population_id`), `field` and
#'   `message`.  [tfl_review_spec()] lists them without stopping.
#'
#'   What depends on the installed cards / cardx is a warning: an argument
#'   in `args` or in a `post` step its function does not have, and a value
#'   that does not fit the argument's kind ([tfl_ard_args()]): `TRUE` or
#'   `FALSE` for a logical, a number (`conf.level` between 0 and 1), one of
#'   the choices (`method = "wilson"`), text in quotes, a formula, a column,
#'   a list (`method.args = list(...)`), a list or formula of selectors
#'   (`fmt_fun = everything() ~ 1L`), an expression not in quotes (a `post`
#'   step's `filter = n >= 2`).  A name or a call is the program's to judge.
#'   A name a cardx function passes on through `...` to a stats or survival
#'   function that has no such argument either is said too
#'   (`ard_stats_t_test(var.eqaul = TRUE)`: `t.test()` would ignore it), and
#'   one `ard_car_anova()` passes on to the `car::Anova()` method of the
#'   model its `x` fits (`x = lm(...), tpye = "III"`: `Anova.lm()` would
#'   ignore it and give type II).
#'   The same for the cards / cardx calls in a `custom` row's `code`, written
#'   with their package (`cards::ard_tabulate(data, denominatr = ...)`,
#'   `cardx::ard_categorical_ci(..., method = "wilson_cc")`) or by the plain
#'   name of a function cards or cardx exports (`ard_tabulate(...)` after
#'   `library(cards)`, unless the code binds that name itself), inside a pipe
#'   or an `ard_stack()` too; the rest of the code is the program's.
#'
#' @section The analyses sheet:
#' `strata` names the variables the analysis is repeated within (cards'
#' strata: a subgroup, a parameter by visit), `|` between them.
#' `denominator` says what the percentages are of: `population`, `row`,
#' `column` or `cell`, another population, a dataset, an analysis data,
#' an object, or numbers (`86`, or `c("Drug X" = 86, "Placebo" = 85)`, each
#' named by a value of the one `by`); blank is the method's default.  Both
#' parts of a percentage are of what the analysis counts: where it counts
#' subjects (`method: subjects`, the nested and the worst-level counts, the
#' headings' N `BIGN`, any analysis of a data of one row a subject), `n` and
#' `N` are the distinct subjects, by the study's subject key, of its data and
#' of its denominator, however many rows a subject has there; any other
#' counts records, over the denominator's records.  A `subjects` row that says
#' no denominator, subjects or population has its own subjects as `N`.  A
#' `custom` analysis takes no `strata` and no `denominator` (its code says
#' them), and a method whose function has no such argument is refused.
#'
#' `method` is a keyword of [tfl_ard_methods()], a `pkg::function`, or a
#' function of the study's own: the study key `source` (on the `study`
#' sheet, `|` between files, relative to the study folder) names the R
#' files that define it.
#'
#' `args` is read as the arguments of a call, in R
#' (`conf.level = 0.9`), and one that does not parse is refused.  An
#' argument a column also gives (`by`, `variables`, `strata`,
#' `denominator`, `statistics`, `overall`) may not be in both: write it
#' in one place.  In `args`, `statistics` is called `statistic` and
#' `overall` is called `.overall`.
#' @return An `tfl_ard_spec`: a list of the sheets.
#' @export
tfl_ard_spec <- function(x, statistics = NULL, methods = NULL) {
  .tfl_ard_spec(x, statistics, methods)
}

# (`blank_notes`: the notes about a blank text test, in what a person wrote;
# off for a definition a study's files and templates make, where tfl_check_spec()
# says them about the report's own rows)
.tfl_ard_spec <- function(x, statistics = NULL, methods = NULL, blank_notes = TRUE) {
  old <- .set_catalogs(statistics, methods)
  on.exit(options(old), add = TRUE)
  x <- .ard_spec_shaped(x)
  m <- stats::na.omit(x$analyses$method)
  own <- !m %in% tfl_ard_methods()$method &
    !grepl("^[A-Za-z.][A-Za-z0-9.]*::[A-Za-z._][A-Za-z0-9._]*$", m) &
    grepl("^[A-Za-z.][A-Za-z0-9._]*$", m)
  # (the own functions named, for a caller that looks them up -- tfl_check_spec():
  # one defined nowhere is a warning, .check_own_fn_rows(); none listening, nothing)
  if (any(own)) {
    signalCondition(structure(class = c("tflspec_ard_own_methods", "condition"), list(
      message = "", call = NULL, methods = unique(m[own]),
      source = .split_bar(.study_value(x, "source", NA)))))
  }
  # (information, not a warning: an own function is a method as good as any.
  # A message of class `tflspec_ard_note`, which tfl_check_spec() shows as a
  # `note` row; spec: SR1266)
  if (any(own) && !length(.split_bar(.study_value(x, "source", NA)))) {
    txt <- sprintf(paste(
      "method(s) %s: not a keyword of tfl_ard_methods(), so read as your",
      "own function(s) -- which the study key `source` should load"),
      paste(unique(m[own]), collapse = ", "))
    message(structure(class = c("tflspec_ard_note", "message", "condition"),
                      list(message = paste0(txt, "\n"), call = NULL)))
  }
  p <- .ard_spec_problems(x)
  if (nrow(p)) {
    .spec_stop(paste(c("The ARD definition is not valid:", p$message),
                     collapse = "\n  "), p, "tflspec_ard_spec_error")
  }
  # an argument the installed function does not have: said now, with the
  # version, rather than by the program when it runs
  # (SR0259: its own warning, of its own class, so that tfl_check_spec() keeps
  # its level -- a warning -- and the other findings are notes)
  k <- .ard_args_unknown(x)
  if (length(k)) {
    warning(structure(class = c("tflspec_ard_arg_warning", "warning", "condition"),
                      list(message = paste(k, collapse = "\n  "), call = NULL)))
  }
  w <- c(.strat_ci_problems(x), .den_population_warnings(x),
         .arrange_distinct_warnings(x),
         if (blank_notes) .blank_text_notes(x))
  if (length(w)) warning(paste(w, collapse = "\n  "), call. = FALSE)
  x
}

# A row whose `denominator` column says `population` and has no population_id:
# the program has `denominator = NULL` and the count uses the column instead
.den_population_warnings <- function(x) {
  a <- x$analyses
  i <- which(is.na(a$population_id) & is.na(a$parent %||% NA) & is.na(a$data %||% NA) &
               (a$denominator %||% rep(NA_character_, nrow(a))) %in% "population")
  sprintf(paste("%s / %s: `denominator: population` and no `population_id`: the row has no analysis set,",
                "so the percentages are of the column; give a `population_id`"),
          a$output_id[i], a$analysis_id[i])
}

# A data row with `distinct` and `arrange`: distinct runs first (spec 1-10-13),
# so the sort does not choose the record that is kept
.arrange_distinct_warnings <- function(x) {
  d <- x$analysis_data
  i <- which(!is.na(d$distinct %||% NA) & !is.na(d$arrange %||% NA))
  sprintf(paste(
    "%s: `distinct` runs before `arrange`, so the sort does not choose the record that is kept (the first one is).",
    "To keep the first record of the sort, give `arrange` and put the step in `then`:",
    "`then: dplyr::distinct(%s, .keep_all = TRUE)`"),
    d$data_id[i], gsub("\\s*\\|\\s*", ", ", d$distinct[i]))
}

# "(none)", what a sheet has for a key's `!unset`: the key left out (its
# argument definition says `unset: omit`), so blank, whatever the column.
# `but`: the columns whose "(none)" says more (`by`: no columns, said so)
.none_left_out <- function(d, but = character()) {
  if (!is.data.frame(d)) return(d)
  for (cn in setdiff(names(d), but)) {
    v <- d[[cn]]
    # (a column of text as a whole, no cell of it alone: a study has thousands)
    none <- if (is.character(v)) grepl("(none)", v, fixed = TRUE) & trimws(v) %in% "(none)" else
      vapply(v, function(v) is.character(v) && length(v) == 1L && trimws(v) %in% "(none)", NA)
    if (any(none)) d[[cn]][none] <- NA
  }
  d
}

# The sheets as tfl_ard_spec() reads them: the analysis data in shape (none,
# written before it was added: empty), a column a definition does not have
# yet (written before it was added) blank
.ard_spec_shaped <- function(x) {
  # (before the default below: `subjects_in: !unset` is a row without it)
  x$analysis_data <- .none_left_out(x$analysis_data)
  # (a records row with no `subjects_in` keeps the subjects of the report's
  # subject-level row adsl_sub, above it -- spec 1-10-3-1 SR0237; a report
  # with none above it: every subject, no error.  Once: shaped, `none` is
  # blank too)
  if (!isTRUE(attr(x, "tflspec_subjects_in")) && is.data.frame(x$analysis_data) &&
      nrow(x$analysis_data) && !is.null(x$analysis_data$subjects_in)) {
    x$analysis_data <- .adata_subjects_in_default(x$analysis_data)
  }
  attr(x, "tflspec_subjects_in") <- TRUE
  x$analysis_data <- .adata_sheet(x)
  # (`by` "(none)": no columns, said so -- .by_needed_problems() reads it
  # before this)
  x$analyses <- .none_left_out(x$analyses)
  # (a definition without condition-defined groups: none; a row of blanks
  # is no level)
  g <- x$groups
  if (!is.null(g) && !is.data.frame(g)) g <- as.data.frame(g, stringsAsFactors = FALSE)
  if (is.null(g)) {
    g <- as.data.frame(stats::setNames(rep(list(character()), 4L), .ard_spec_sheets$groups),
                       stringsAsFactors = FALSE)
  }
  blank <- if (nrow(g)) apply(is.na(g) | g == "", 1L, all) else logical()
  x$groups <- g[!blank, , drop = FALSE]
  for (s in intersect(names(.ard_spec_sheets), names(x))) {
    for (c in setdiff(.ard_spec_sheets[[s]], names(x[[s]]))) {
      x[[s]][[c]] <- rep(NA_character_, nrow(x[[s]]))
    }
  }
  structure(x, class = "tfl_ard_spec")
}

# One problem of an analysis (row `i` of `a`), keyed by its analysis_id
.ard_problem <- function(a, i, field, message) {
  if (!length(message)) return(.spec_problems_empty())
  .spec_problem(message, "analyses", a$output_id[i],
                if (is.na(a$analysis_id[i])) "" else a$analysis_id[i], field)
}

# what the retired study key `output` stops with
.ard_output_retired <- paste(
  "the study key `output` is retired: the place of the ARD is fixed (each report's",
  "output/ard/report/<id>.rds; a run collects them into output/ard/ard.rds).",
  "Remove the key")

# Every problem of an ARD definition (.spec_problems_keyed()'s rows), in
# the order of the lines tfl_ard_spec() stops with
.ard_spec_problems <- function(x) {
  a <- x$analyses
  pr <- list(.spec_problems_empty())
  add <- function(i, field, message) {
    pr[[length(pr) + 1L]] <<- .ard_problem(a, i, field, message)
  }
  for (k in c("output_id", "analysis_id", "method")) {
    i <- which(is.na(a[[k]]))
    # (no method: a value or a model its code makes)
    if (k == "method") i <- i[!vapply(i, function(j) .item_by_code(a[j, ]), TRUE)]
    if (length(i)) add(i[1L], k, sprintf("`analyses$%s` is blank in row(s) %s",
                                         k, paste(i, collapse = ", ")))
  }
  # the study key `output` (where the study ARD went) is retired: the place
  # is fixed (canon 11-29, tflspec#1027)
  if (!is.na(.study_value(x, "output", NA))) {
    pr[[length(pr) + 1L]] <- .spec_problem(.ard_output_retired, "study", row = "output",
                                           field = "value")
  }
  dup <- duplicated(paste(a$output_id, a$analysis_id))
  if (any(dup)) add(which(dup)[1L], "analysis_id", sprintf(
    "output_id / analysis_id repeated: %s",
    paste(unique(paste(a$output_id, a$analysis_id)[dup]), collapse = ", ")))
  # (the id heads the analysis as one line, `name` is an object of the program)
  tag <- gsub("\\s+", " ", paste(a$output_id, a$analysis_id, sep = " / "))
  for (i in grep("[\r\n]", a$analysis_id)) add(i, "analysis_id", sprintf("%s: an `id` is one line", tag[i]))
  nm <- trimws(as.character(a$name %||% rep(NA, nrow(a))))
  for (i in which(!is.na(nm) & nzchar(nm) & make.names(nm) != nm)) {
    add(i, "name", sprintf("%s: `name: %s` is no name of an R object: letters, digits, `.` and `_`, a letter first",
                           tag[i], gsub("\\s+", " ", nm[i])))
  }
  pr <- c(pr, list(.ard_parent_problems(a), .adata_problems(x, a), .ard_groups_problems(x, a)))
  for (i in which(!is.na(a$post %||% rep(NA, nrow(a))))) {
    tag <- paste(a$output_id[i], a$analysis_id[i], sep = " / ")
    if (!is.na(a$parent[i] %||% NA)) {
      add(i, "post", sprintf(paste(
        "%s: `post` works on an analysis's ARD; inside %s it goes on the",
        "parent's row"), tag, a$parent[i]))
    }
    for (st in .split_post(a$post[i])) {
      p <- .post_problem(st)
      if (!is.null(p)) add(i, "post", sprintf("%s: `post` %s", tag, p))
    }
  }
  m <- a$method
  known <- m %in% tfl_ard_methods()$method
  pkgfun <- grepl("^[A-Za-z.][A-Za-z0-9.]*::[A-Za-z._][A-Za-z0-9._]*$", m)
  own <- !known & !pkgfun & grepl("^[A-Za-z.][A-Za-z0-9._]*$", m)
  bad <- which(!is.na(m) & !known & !pkgfun & !own)
  if (length(bad)) add(bad[1L], "method", sprintf(
    "unknown method(s): %s (a keyword of tfl_ard_methods(), pkg::function, or a function the study key `source` loads)",
    paste(unique(m[bad]), collapse = ", ")))
  for (i in which(!is.na(a$args))) {
    p <- .args_problem(a$args[i])
    if (!is.null(p)) add(i, "args", sprintf(
      "%s / %s: `args` does not read as R arguments (%s)", a$output_id[i],
      a$analysis_id[i], gsub("\\s+", " ", p)))
  }
  pr <- c(pr, list(.ard_column_list_problems(a)))
  # one argument, one place: a column that gives an argument of the call
  # and `args` may not both give it (else one of them is dropped unseen)
  km <- tfl_ard_methods()
  for (i in which(!is.na(a$args))) {
    if (!is.null(.args_problem(a$args[i]))) next
    k <- .method_key(a$method[i], km)
    passes_stats <- !is.na(k) && (km$kind[k] %in%
      c("continuous", "categorical", "missing") ||
        identical(.method_form(km, k, km$call[k]), "subjects"))
    col_arg <- c(by = "by", variables = "variables", strata = "strata",
                 denominator = "denominator",
                 statistics = if (passes_stats) "statistic")
    twice <- names(col_arg)[!is.na(unlist(a[i, names(col_arg)])) &
                              col_arg %in% .args_given(a$args[i])]
    for (cn in twice) add(i, cn, sprintf(
      "%s / %s: `%s` is given twice, by the `%s` column and in `args`; write it in one place",
      a$output_id[i], a$analysis_id[i], col_arg[[cn]], cn))
  }
  # a function its package (installed) does not export: the program would
  # stop on it; said here with the installed version
  for (i in which(!is.na(a$method) & grepl("::", a$method, fixed = TRUE))) {
    v <- .pkg_fn_missing(a$method[i])
    if (!is.null(v)) add(i, "method", sprintf("%s / %s: %s", a$output_id[i], a$analysis_id[i], v))
  }
  for (col in c("strata", "denominator")) {
    for (i in which(!is.na(a[[col]] %||% rep(NA, nrow(a))))) {
      tag <- paste(a$output_id[i], a$analysis_id[i], sep = " / ")
      if (identical(a$method[i], "custom")) {
        add(i, col, sprintf("%s: a `custom` analysis takes no `%s` (its code says it)",
                            tag, col))
        next
      }
      f <- .method_fun(a$method[i])
      if (!is.null(f) && !any(c(col, "...") %in% names(formals(f)))) {
        add(i, col, sprintf("%s: %s takes no `%s`", tag, a$method[i], col))
      }
    }
  }
  # optional: its variables the data may not have (a template's default
  # list), written any_of(); yes / no
  op <- a$optional %||% rep(NA_character_, nrow(a))
  for (i in which(!is.na(op) & nzchar(op))) {
    if (is.na(.ard_yes(op[i]))) {
      add(i, "optional", sprintf("%s / %s: `optional` is TRUE or FALSE; got %s",
                                 a$output_id[i], a$analysis_id[i], op[i]))
    }
  }
  # overall: the analysis again without its by (a Total column); a call's
  # own analysis with a by, or a stack's (.overall = TRUE)
  ov <- a$overall %||% rep(NA_character_, nrow(a))
  for (i in which(!is.na(ov))) {
    tag <- paste(a$output_id[i], a$analysis_id[i], sep = " / ")
    if (is.na(.ard_yes(ov[i]))) {
      add(i, "overall", sprintf("%s: `overall` is TRUE or FALSE; got %s",
                                tag, sQuote(ov[i])))
      next
    }
    if (!isTRUE(.ard_yes(ov[i]))) next
    if (!is.na(a$parent[i] %||% NA)) {
      add(i, "overall", sprintf(paste(
        "%s: inside %s the overall is the parent's: set `overall` on its row"),
        tag, a$parent[i]))
    } else if (.wrapper_call(a$method[i]) %in% c("custom",
                                                 "cards::ard_strata",
                                                 "cards::ard_pairwise")) {
      add(i, "overall", sprintf("%s: a `%s` analysis takes no `overall`%s",
                                tag, a$method[i],
                                if (identical(a$method[i], "custom"))
                                  " (its code says it)" else ""))
    } else if (is.na(a$by[i])) {
      add(i, "overall", sprintf(
        "%s: `overall` repeats the analysis without its `by`, and it has none",
        tag))
    } else if (".overall" %in% .args_given(a$args[i])) {
      add(i, "overall", sprintf(
        "%s: `.overall` is given twice, by the `overall` column and in `args`; write it in one place",
        tag))
    }
  }
  den <- a$denominator %||% rep(NA, nrow(a))
  num <- lapply(den, .den_numbers)
  bad <- which(!is.na(den) & vapply(num, is.null, NA) &
                 !den %in% c(.den_words, .objects_sheet(x)$object_id,
                             x$populations$population_id,
                             x$datasets$dataset,
                             x$analysis_data$data_id))
  if (length(bad)) add(bad[1L], "denominator", sprintf(
    "denominator(s) %s: population, row, column, cell, a population, a dataset, an analysis data, an object or numbers (86, or c(\"Drug X\" = 86, \"Placebo\" = 85))",
    paste(unique(den[bad]), collapse = ", ")))
  for (i in which(vapply(num, function(n) length(n) == 1L && is.na(n), NA))) {
    add(i, "denominator", sprintf(
      "%s / %s: denominator %s: the numbers are whole and each named by a value of the by: c(\"Drug X\" = 86, \"Placebo\" = 85)",
      a$output_id[i], a$analysis_id[i], den[i]))
  }
  for (i in which(vapply(num, function(n) !is.null(names(n)), NA))) {
    if (length(.split_bar(a$by[i])) != 1L) add(i, "denominator", sprintf(
      "%s / %s: a denominator by value (%s) needs one by variable; the analysis has %s",
      a$output_id[i], a$analysis_id[i], den[i],
      if (is.na(a$by[i])) "none" else paste(.split_bar(a$by[i]), collapse = ", ")))
  }
  # `population` as the denominator of a row with no population_id: the
  # program writes `denominator = NULL` (a row that reads an analysis data has
  # the subjects of its data rows instead).  A method whose default it is stops
  # there (cards: the denominator is NULL); a column that says it names no
  # analysis set and counts by the column instead -- the warning, below
  km0 <- tfl_ard_methods()
  for (i in which(is.na(a$population_id) & is.na(a$parent %||% NA) & is.na(a$data %||% NA))) {
    k <- .method_key(a$method[i], km0)
    if (is.na(k) || !grepl("\\bdenominator\\s*=\\s*population\\b", km0$defaults[k]) ||
          !is.na(a$denominator[i] %||% NA) || "denominator" %in% .args_given(a$args[i])) next
    add(i, "population_id", sprintf(
      "%s / %s: %s counts against the population (its default denominator) and the row has no `population_id`: give one, or a `denominator`",
      a$output_id[i], a$analysis_id[i], a$method[i]))
  }
  ds_a <- which(!is.na(a$dataset) & !a$dataset %in% x$datasets$dataset)
  pops <- x$populations
  ds_p <- which(!is.na(pops$dataset) & !pops$dataset %in% x$datasets$dataset)
  miss <- unique(c(a$dataset[ds_a], pops$dataset[ds_p]))
  if (length(miss)) {
    msg <- sprintf("dataset(s) not in `datasets`: %s", paste(miss, collapse = ", "))
    if (length(ds_a)) add(ds_a[1L], "dataset", msg) else
      pr[[length(pr) + 1L]] <- .spec_problem(msg, "populations", NA_character_,
                                             .na_or(pops$population_id[ds_p[1L]], ""),
                                             "dataset")
  }
  bad <- which(!is.na(a$population_id) &
                 !a$population_id %in% x$populations$population_id)
  if (length(bad)) add(bad[1L], "population_id", sprintf(
    "population(s) not in `populations`: %s",
    paste(unique(a$population_id[bad]), collapse = ", ")))
  keys <- tfl_ard_methods()
  st <- tfl_ard_statistics()
  for (i in seq_len(nrow(a))) {
    k <- .method_key(a$method[i], keys)
    s <- .split_bar(a$statistics[i])
    if (!is.na(k) && keys$kind[k] == "continuous") {
      bad <- setdiff(s, st$statistic[st$kind == "continuous"])
      if (length(bad)) add(i, "statistics", sprintf(
        paste0("%s / %s: no continuous statistic %s (see tfl_ard_statistics(); to add one, ",
               "add a row to the standard's ard_statistics.yml, tfl_read_ard_statistics())"),
        a$output_id[i], a$analysis_id[i], paste(bad, collapse = ", ")))
    }
    f <- .parse_formats(a$formats[i])
    # (a set's name: under "*" or a variable, R/format_sets.R)
    ref <- !is.na(f) & .fmtset_name_ok(f) & !grepl(":", names(f), fixed = TRUE)
    bad <- names(f)[(is.na(f) | !.fmt_ok(f)) & !ref]
    if (length(bad)) add(i, "formats", sprintf(
      "%s / %s: formats are statistic=format, the format xx.x, xx.x%%, xx.x*1000, a number of decimals, significant digits (4s) or pvalue (%s)",
      a$output_id[i], a$analysis_id[i], paste(bad, collapse = ", ")))
    if (any(ref)) {
      m <- tryCatch({
        .analysis_fmt(a[i, , drop = FALSE], keys, x, k)
        NULL
      }, error = conditionMessage)
      if (!is.null(m)) add(i, "formats", m)
    }
  }
  pr <- c(pr, list(.fmtset_var_problems(a, x, keys)))
  cust <- which(a$method %in% "custom" & is.na(a$code))
  if (length(cust)) add(cust[1L], "code", "a `custom` analysis needs its `code`")
  # a value or a model is not an ARD: `method: custom` (an ARD its code
  # makes) is not one of them (SR0886)
  for (i in which(a$method %in% "custom")) {
    ty <- .item_type(a[i, ])
    if (ty %in% c("value", "model")) add(i, "method", sprintf(paste(
      "item `%s`: a `type: %s` item cannot have `method: custom`.",
      "To make an object, delete `method:`; to make an ARD, delete `type:`."),
      a$analysis_id[i], ty))
  }
  pr <- c(pr, list(.objects_problems(x), .old_pop_names_problems(x), .records_problems(x)))
  p <- do.call(rbind, pr)
  rownames(p) <- NULL
  p
}

# A `by`, `variables` or `strata` cell lists its columns with `|`
# (`PARAM | tox_dir | BTOXGRL`); each piece is written into the call as it
# is.  A piece that is not one R expression -- columns between commas or
# spaces, `TRTA, AESEV` -- would give the call `by = TRTA, AESEV`: AESEV
# then reaches the next argument by its position (ard_tabulate()'s
# `strata`) and the counts change with no error, or (`TRTA AESEV`) the
# program does not parse.  A selector (`c(A, B)`, `starts_with("LB")`)
# is one expression and passes.
.ard_column_list_problems <- function(a) {
  pr <- list(.spec_problems_empty())
  one_expr <- function(p) !is.null(tryCatch(str2lang(p), error = function(e) NULL))
  for (cn in intersect(c("by", "variables", "strata"), names(a))) {
    for (i in which(!is.na(a[[cn]]) & nzchar(trimws(a[[cn]])))) {
      pieces <- .split_bar(a[[cn]][i])
      bad <- pieces[nzchar(pieces) & !vapply(pieces, one_expr, NA)]
      if (!length(bad)) next
      fix <- vapply(pieces, function(p) {
        if (one_expr(p) || !nzchar(p)) return(p)
        w <- strsplit(trimws(p), "[[:space:]]*,[[:space:]]*|[[:space:]]+")[[1L]]
        paste(w[nzchar(w)], collapse = " | ")
      }, "")
      pr[[length(pr) + 1L]] <- .ard_problem(a, i, cn, sprintf(paste0(
        "%s / %s: `%s` lists its columns with `|`: %s, not %s (written as it ",
        "is, the call would pass the other columns to other arguments by ",
        "their position, or not parse)"),
        a$output_id[i], a$analysis_id[i], cn,
        paste(fix[nzchar(fix)], collapse = " | "),
        paste(sQuote(bad, FALSE), collapse = ", ")))
    }
  }
  do.call(rbind, pr)
}

# `a`, or `b` when it is NA or empty
.na_or <- function(a, b) if (length(a) && !is.na(a[1L])) a[1L] else b

# An analysis run inside another (`parent`): the parent is an analysis of
# the same report that runs others (cards::ard_stack(), ard_strata(),
# ard_pairwise()), and the rows inside take its data -- they say what is
# computed, not on what.  The problems as rows (.ard_problem()).
.ard_parent_problems <- function(a) {
  par <- a$parent %||% rep(NA_character_, nrow(a))
  # a wrapper's keyword (`stack`, `subgroups`, `pairwise`) as its function
  wm <- .wrapper_call(a$method)
  pr <- list(.spec_problems_empty())
  add <- function(i, field, message) {
    pr[[length(pr) + 1L]] <<- .ard_problem(a, i, field, message)
  }
  tag <- function(i) paste(a$output_id[i], a$analysis_id[i], sep = " / ")
  for (i in which(!is.na(par))) {
    p <- which(a$output_id == a$output_id[i] & a$analysis_id == par[i])
    if (!length(p)) {
      add(i, "parent", sprintf("%s: parent %s is not an analysis of %s", tag(i),
                               par[i], a$output_id[i]))
      next
    }
    p <- p[1L]
    if (!wm[p] %in% .ard_wrappers) {
      add(i, "parent", sprintf(paste(
        "%s: its parent %s runs no other analyses -- a parent's method is",
        "one of %s"), tag(i), par[i],
        paste(c(names(.ard_wrapper_keywords), .ard_wrappers), collapse = ", ")))
      next
    }
    if (!is.na(par[p])) {
      add(i, "parent", sprintf("%s: its parent %s is inside another itself",
                               tag(i), par[i]))
    }
    own <- c(intersect("data", names(a)), "dataset", "population_id", "where",
             if (identical(wm[p], "cards::ard_stack")) c("by", "strata"))
    set <- own[!is.na(unlist(a[i, own]))]
    if (length(set)) {
      add(i, set[1L], sprintf(
        "%s: %s %s the parent's (%s); leave blank", tag(i),
        paste0("`", set, "`", collapse = ", "),
        if (length(set) > 1L) "are" else "is", par[i]))
    }
    if (wm[i] %in% c("subjects", "custom", .ard_wrappers)) {
      add(i, "method", sprintf("%s: a `%s` analysis cannot run inside %s",
                               tag(i), a$method[i], par[i]))
    }
    if (.names_data(a[i, ])) {
      add(i, "args", sprintf(paste(
        "%s: inside %s the data is the parent's, so its args may not name",
        "`data` or `population`"), tag(i), par[i]))
    }
  }
  for (p in which(wm %in% .ard_wrappers)) {
    kids <- which(!is.na(par) & par == a$analysis_id[p] &
                    a$output_id == a$output_id[p])
    if (!length(kids)) next
    if (!identical(wm[p], "cards::ard_stack") && length(kids) > 1L) {
      add(p, "method", sprintf("%s: %s runs one analysis; %d name it as parent",
                               tag(p), a$method[p], length(kids)))
    }
    if (identical(wm[p], "cards::ard_pairwise") &&
        length(.split_bar(a$variables[p])) != 1L) {
      add(p, "variables", sprintf(
        "%s: ard_pairwise() compares the pairs of ONE column's levels: `variables`",
        tag(p)))
    }
    if (identical(wm[p], "cards::ard_stack")) {
      v <- unlist(lapply(kids, function(k) .split_bar(a$variables[k])))
      if (anyDuplicated(v)) {
        add(p, "variables", sprintf(paste(
          "%s: %s is analysed by two of the analyses inside it, whose rows",
          "could not be told apart; make one of them an analysis of its own"),
          tag(p), paste(unique(v[duplicated(v)]), collapse = ", ")))
      }
      keys <- tfl_ard_methods()
      for (k in kids) {
        kk <- .method_key(a$method[k], keys)
        kind <- if (is.na(kk)) "" else keys$kind[kk]
        if (!is.na(a$statistics[k]) &&
            !kind %in% c("continuous", "categorical", "missing")) {
          add(k, "statistics", sprintf(paste(
            "%s: inside a stack, `statistics` cannot keep some of what %s",
            "gives; make it an analysis of its own"), tag(k), a$method[k]))
        }
      }
    }
  }
  do.call(rbind, pr)
}

# The analyses as ARS sees them: an analysis inside another is one of its
# own, on the parent's data, analysis set and condition, grouped by the
# parent's groups (a stack's by; the subgroups of ard_strata()); the parent
# that only runs them is not an analysis.
.ard_spec_flat <- function(a) {
  par <- a$parent %||% rep(NA_character_, nrow(a))
  if (all(is.na(par))) return(a)
  wm <- .wrapper_call(a$method)
  drop <- logical(nrow(a))
  for (i in which(!is.na(par))) {
    p <- which(a$output_id == a$output_id[i] & a$analysis_id == par[i])[1L]
    if (is.na(p)) next
    for (cn in c("dataset", "population_id", "where")) a[[cn]][i] <- a[[cn]][p]
    # a stack's overall (.overall = TRUE) is each of its analyses'
    if (identical(wm[p], "cards::ard_stack") && !is.null(a$overall)) {
      a$overall[i] <- a$overall[p]
    }
    grp <- c(.split_bar(a$by[p]),
             if (!identical(wm[p], "cards::ard_stack"))
               c(.split_bar(a$strata[p]), .split_bar(a$by[i])))
    a$by[i] <- if (length(grp)) paste(unique(grp), collapse = " | ") else NA
    drop[p] <- TRUE
  }
  a <- a[!drop, , drop = FALSE]
  a$parent <- NA_character_
  rownames(a) <- NULL
  a
}

# The `post` column: steps on the ARD after the call, each a call whose
# first argument -- the ARD -- is left out
# (`cards::add_calculated_row(expr = sd / sqrt(N), stat_name = "se")`),
# `|` between them.  A `|` inside a call (an R "or") is the call's.
.split_post <- function(x) {
  if (is.null(x) || is.na(x) || !nzchar(trimws(x))) return(character())
  ch <- strsplit(x, "", fixed = TRUE)[[1L]]
  depth <- cumsum(ch %in% c("(", "[", "{")) - cumsum(ch %in% c(")", "]", "}"))
  quote <- character()
  cut <- integer()
  for (i in seq_along(ch)) {
    if (length(quote)) {
      if (ch[i] == quote && (i == 1L || ch[i - 1L] != "\\")) quote <- character()
      next
    }
    if (ch[i] %in% c("\"", "'")) quote <- ch[i]
    else if (ch[i] == "|" && depth[i] == 0L) cut <- c(cut, i)
  }
  parts <- substring(x, c(1L, cut + 1L), c(cut - 1L, nchar(x)))
  parts <- trimws(parts)
  parts[nzchar(parts)]
}

# what is wrong with one step of `post`, or NULL
.post_problem <- function(step) {
  e <- tryCatch(str2lang(step), error = function(e) NULL)
  fn <- if (is.call(e)) paste(deparse(e[[1L]]), collapse = "") else ""
  named <- grepl("^([A-Za-z.][A-Za-z0-9._]*:::?)?[A-Za-z.][A-Za-z0-9._]*$", fn)
  if (!named) {
    return(sprintf("`%s` is not a call (a function with its arguments, the ARD left out)",
                   step))
  }
  f <- .fn_lookup(fn)
  if (is.function(f) && !length(formals(f))) {
    return(sprintf("%s takes no ARD", fn))
  }
  NULL
}

# A report's code lists, each variable's values in their order and what
# each is in the ARD: the `codelists` sheet of a table definition, or a
# data frame with `output_id`, `variable`, `value`, `label` and `order`.  A
# variable's list is the labels named by their values (c(F = "Female"))
# when any value has a label (one without stays itself), else the values
# alone.  A code list is a report's: a row without `output_id` stops.
# `vars`: only these variables (the ones the report's program reads); NULL,
# all the report's.  Rows with a `list` cell are a reference to the study's
# list: with no code (one the study has not got, as the sheets keep it)
# they stop, naming the list (.cl_rows_from_study()), never dropped; a
# writer that knows the study makes them again from its lists first.
.codelist_levels <- function(codelists, output_id = NULL, vars = NULL) {
  if (is.null(codelists)) return(NULL)
  if (inherits(codelists, "tfl_table_spec") || (is.list(codelists) &&
                                                !is.data.frame(codelists))) {
    codelists <- codelists$codelists
  }
  if (!is.data.frame(codelists) || !nrow(codelists)) return(NULL)
  d <- as.data.frame(codelists, stringsAsFactors = FALSE)
  # (checked once while the code lists are the same: a call for every
  # report as a study opens; bad ones fail every call, nothing is kept)
  if (!identical(.codelist_memo$checked, d)) {
    .codelists_check(d)
    .codelist_memo$checked <- d
  }
  if (length(output_id) != 1L || is.na(output_id)) return(NULL)
  d <- d[d$output_id %in% output_id & !is.na(d$variable), , drop = FALSE]
  if (!is.null(vars)) d <- d[d$variable %in% vars, , drop = FALSE]
  d <- .cl_rows_from_study(d, NULL, "the program's code lists", "stop")
  d <- d[!is.na(d$value), , drop = FALSE]
  if (!nrow(d)) return(NULL)
  ord <- suppressWarnings(as.numeric(d$order %||% NA))
  d <- d[order(match(d$variable, unique(d$variable)), is.na(ord), ord), , drop = FALSE]
  d <- d[!duplicated(d[c("variable", "value")]), , drop = FALSE]
  lab <- if (is.null(d$label)) rep(NA_character_, nrow(d)) else as.character(d$label)
  lab[!is.na(lab) & !nzchar(trimws(lab))] <- NA
  open <- if (is.null(d$open)) rep(NA, nrow(d)) else d$open
  drop <- if (is.null(d$drop_empty)) rep(NA, nrow(d)) else d$drop_empty
  lapply(split(seq_len(nrow(d)), factor(d$variable, levels = unique(d$variable))),
         function(i) {
           v <- as.character(d$value[i])
           l <- lab[i]
           out <- if (all(is.na(l))) v else stats::setNames(ifelse(is.na(l), v, l), v)
           # (a list the report did not write, taken by the variable's name: SR1546)
           if (all(open[i] %in% TRUE)) attr(out, "open") <- TRUE
           if (all(open[i] %in% TRUE) && all(drop[i] %in% TRUE)) attr(out, "drop_empty") <- TRUE
           out
         })
}
.codelist_memo <- new.env(parent = emptyenv())

# A report's code lists' `under`: each variable's values with one, named,
# the value one level out they sit under (complete_hierarchy()), as the
# data have them.  NULL when none has one.
.codelist_under <- function(codelists, output_id = NULL, vars = NULL) {
  if (inherits(codelists, "tfl_table_spec") || (is.list(codelists) &&
                                                !is.data.frame(codelists))) {
    codelists <- codelists$codelists
  }
  if (!is.data.frame(codelists) || is.null(codelists$under) ||
      length(output_id) != 1L || is.na(output_id)) return(NULL)
  d <- as.data.frame(codelists, stringsAsFactors = FALSE)
  d <- d[d$output_id %in% output_id & !is.na(d$variable) & !is.na(d$value) &
           !is.na(d$under) & nzchar(trimws(d$under)), , drop = FALSE]
  if (!is.null(vars)) d <- d[d$variable %in% vars, , drop = FALSE]
  if (!nrow(d)) return(NULL)
  lapply(split(seq_len(nrow(d)), factor(d$variable, levels = unique(d$variable))),
         function(i) stats::setNames(trimws(as.character(d$under[i])), as.character(d$value[i])))
}

# Each report's `under` (NULL when no report has any)
.codelist_under_by <- function(codelists, a) {
  outs <- unique(a$output_id)
  un <- lapply(stats::setNames(outs, outs), function(o)
    .codelist_under(codelists, o, .ard_read_vars(a[a$output_id == o, , drop = FALSE])))
  if (all(lengths(un) == 0L)) NULL else un
}

# Every code list row names its report (no study-wide rows)
.codelists_check <- function(d) {
  if (!is.null(d) && nrow(d) && !"output_id" %in% names(d)) {
    .ard_stop("The code lists have no `output_id` column.\n",
              "  A code list is a report's: give each row its report.")
  }
  .pb_stop_first(.codelists_problems(d))
}

.codelists_problems <- function(d) {
  if (is.null(d) || !nrow(d) || !"output_id" %in% names(d)) return(.pb_none())
  used <- !is.na(d$variable) | !is.na(d$value)
  blank <- which(used & (is.na(d$output_id) | !nzchar(trimws(d$output_id))))
  .pb(sprintf(paste0(
    "Row %d of the code lists (%s) has no `output_id`.\n",
    "  A code list is a report's: give the report, and copy the rows into ",
    "each report that uses them."),
    blank, paste(d$variable[blank], d$value[blank], sep = " / ")),
    blank, rep("output_id", length(blank)))
}

# The columns a report's analyses read as variables: by, strata, variables,
# and the names their own R (args, code, post) uses
.ard_read_vars <- function(a) {
  cols <- unlist(lapply(c("by", "strata", "variables"), function(cn)
    unlist(lapply(a[[cn]], .split_bar))))
  # (an item's calls, ards:, read their own by, strata and variables)
  calls <- if (is.list(a$ards)) unlist(a$ards, recursive = FALSE)
  cols <- c(cols, unlist(lapply(calls, function(e)
    unlist(lapply(unlist(e[intersect(c("by", "strata", "variables"), names(e))]), .split_bar)))))
  r <- unlist(lapply(c("args", "code", "post"), function(cn) a[[cn]]))
  r <- r[!is.na(r) & nzchar(r)]
  # (`args` is the argument list of a call: `over_variables = TRUE, worst =
  # AESEV` does not parse by itself)
  syms <- unlist(lapply(r, function(txt) tryCatch(all.names(parse(text = txt)),
                                                  error = function(e) tryCatch(
                                                    all.names(parse(text = paste0("list(", txt, ")"))),
                                                    error = function(e2) NULL))))
  unique(c(cols, syms))
}

# The code lists as the ARD program and its fingerprint take them: each
# variable's codes in their order, no labels (canon 11-28, CANON-3: a
# label reaches a table only through the report program's plan_labels(),
# so a label-only change leaves the ARD as it was).  An unnamed vector, the
# shape of a list without labels: set_levels() and relevel_ard() read its
# values, and a narrowed list is `intersect(cl_x, c(...))` (.narrow_expr()).
.codelist_codes_only <- function(levels) {
  if (!length(levels)) return(levels)
  lapply(levels, function(cl) {
    out <- if (is.null(names(cl))) cl else names(cl)
    if (isTRUE(attr(cl, "open"))) attr(out, "open") <- TRUE
    if (isTRUE(attr(cl, "drop_empty"))) attr(out, "drop_empty") <- TRUE
    out
  })
}

# An analysis row's `missing_under` with each level as its code: the level of
# the parent's code list by its label (the label of a code), else the text as it
# is (it is the code).  `lists`: the study's code lists by name, a code the
# name and its label the value (.study_codelists()); `rows`: the reports' own
# lists (.report_codelists()), a report's before the study's.  The ARD program has the
# codes only, so the label is turned into the code here, once, for the
# preview and the program alike.
.missing_under_codes <- function(a, lists, rows = NULL) {
  out <- a$missing_under
  for (i in which(!is.na(out) & nzchar(trimws(out)))) {
    pieces <- .split_bar(out[i])
    pieces <- vapply(pieces, function(piece) {
      at <- regexpr("=", piece, fixed = TRUE)
      rest <- trimws(substring(piece, at + 1L))
      on <- regexpr(":", rest, fixed = TRUE)
      if (at < 0L || on < 0L) return(piece)
      parent <- trimws(substr(rest, 1L, on - 1L))
      level <- trimws(substring(rest, on + 1L))
      own <- rows[rows$output_id %in% a$output_id[i] & rows$variable %in% parent, , drop = FALSE]
      cl <- if (NROW(own)) stats::setNames(own$label, own$value) else lists[[parent]]
      code <- if (!is.null(names(cl))) names(cl)[cl %in% level]
      if (length(code)) level <- code[1L]
      sprintf("%s = %s: %s", trimws(substr(piece, 1L, at - 1L)), parent, level)
    }, "")
    out[i] <- paste(pieces, collapse = " | ")
  }
  out
}

# Each report's code lists for its ARD (NULL when none has any)
.codelist_levels_by <- function(codelists, a) {
  outs <- unique(a$output_id)
  lv <- lapply(stats::setNames(outs, outs), function(o)
    .codelist_levels(codelists, o, .ard_read_vars(a[a$output_id == o, , drop = FALSE])))
  if (all(lengths(lv) == 0L)) NULL else lv
}

# Every code list of one report, its own and those taken by a variable's
# name, for data no analysis need read: a figure drawn from the data, a
# report with no analyses (SR1546); NULL for none
.data_levels <- function(x, codelists, output_id) {
  lv <- .codelist_codes_only(.codelist_levels(codelists, output_id))
  if (!length(lv)) return(NULL)
  lv <- .levels_less_rows(x, stats::setNames(list(lv), output_id))[[1L]]
  if (length(lv)) lv
}

# ... without the variables a data row of the report gives their levels (SR1200)
.levels_less_rows <- function(x, lv) {
  for (o in names(lv)) {
    lv[o] <- list(lv[[o]][setdiff(names(lv[[o]]), .levels_vars(.adata_of(.adata_sheet(x), o)$levels))])
  }
  lv
}

.study_value <- function(x, key, default) {
  v <- x$study$value[match(key, x$study$key)]
  if (length(v) && !is.na(v)) v else default
}

.r_name <- function(x) make.names(tolower(x))

.reader <- function(path) {
  .data_code(path, .path_code(path))
}

# Does the R a row writes itself (args, code) name `data` or `population`?
.names_data <- function(r) {
  txt <- c(r$args, r$code)
  txt <- txt[!is.na(txt) & nzchar(txt)]
  if (!length(txt)) return(FALSE)
  syms <- tryCatch(unlist(lapply(txt, function(t)
    all.names(parse(text = paste0("f(", t, "\n)"), keep.source = FALSE)))),
    error = function(e) {
      # code that is not a call's arguments (custom): parse it whole
      tryCatch(all.names(parse(text = txt, keep.source = FALSE)),
               error = function(e) c("data", "population"))
    })
  any(c("data", "population") %in% syms)
}

# The function a method calls, when it can be found (else NULL)
.method_fun <- function(m) {
  keys <- tfl_ard_methods()
  k <- .method_key(m, keys)
  fn <- if (is.na(k)) m else keys$call[k]
  # (no method: a value or a model its code makes)
  if (is.na(fn) || startsWith(fn, "(")) return(NULL)
  f <- .fn_lookup(fn)
  if (is.null(f) && grepl("::", fn, fixed = TRUE)) .not_checked_add(fn)
  f
}

# Why `pkg::fn` cannot be called: its package is installed but has no such
# function (with the version: a function of a later or an earlier one).
# NULL when it can be, or when the package is not installed (nothing to
# compare with: the program says so when it runs).
.pkg_fn_missing <- function(call) {
  pkg <- sub("::.*$", "", call)
  fn <- sub("^.*::", "", call)
  if (!requireNamespace(pkg, quietly = TRUE)) return(NULL)
  if (fn %in% getNamespaceExports(pkg)) return(NULL)
  sprintf("the installed %s %s has no %s()", pkg, .pkg_version(pkg), fn)
}

# the continuous statistics the ARD program computes (not cards)
.computed_stats <- function() {
  d <- tfl_ard_statistics("continuous")
  d$statistic[!is.na(d$fun)]
}

# The computed statistics whose function takes a confidence level
# (`conf.level`, SR1241); `but`: without those whose default it is already
.level_stats <- function(but = NULL) {
  d <- tfl_ard_statistics("continuous")
  d <- d[!is.na(d$fun) & startsWith(d$fun, "function("), ]
  dflt <- lapply(d$fun, function(f) as.list(str2lang(f)[[2L]])[["conf.level"]])
  keep <- !vapply(dflt, is.null, NA)
  if (!is.null(but)) keep <- keep & !vapply(dflt, identical, NA, tryCatch(str2lang(but), error = function(e) NULL))
  d$statistic[keep]
}

# An analysis's confidence level (`conf.level` of its `args`, as text) when
# one of its statistics takes it; NULL when none does
.stats_level <- function(stats, args) {
  v <- tryCatch(.args_list(args), error = function(e) list())[["conf.level"]]
  if (is.null(v) || !any(.split_bar(stats) %in% .level_stats())) return(NULL)
  paste(deparse(v, width.cutoff = 500L), collapse = " ")
}

# a format: xx.x, xx.x%, xx.x*1000, a number of decimals, a number of
# significant digits (4s) or pvalue
.fmt_ok <- function(f) {
  grepl("^(x+(\\.x+)?(%|[*][1-9][0-9]*)?|[0-9]+|[1-9][0-9]*s|pvalue)$", f)
}

# `mean=xx.x | AGE:sd=xx.xx` as a named vector
.parse_formats <- function(x) {
  p <- .split_bar(x)
  if (!length(p)) return(character())
  k <- trimws(sub("=.*$", "", p))
  v <- trimws(sub("^[^=]*=", "", p))
  v[!grepl("=", p, fixed = TRUE)] <- NA
  stats::setNames(v, k)
}

# The cards / cardx functions whose call takes fmt_fun (that of their
# data.frame method; cards 0.9.0, cardx 0.3.4), for when the package is not
# there to ask.  The rest -- cardx's tests, CIs and models, ard_stack(),
# ard_stack_hierarchical(), ard_total_n() -- get their formats after the
# call (fmt_ard()).
.fmt_fun_known <- c("cards::ard_summary", "cards::ard_tabulate",
                    "cards::ard_tabulate_value", "cards::ard_missing",
                    "cards::ard_hierarchical", "cards::ard_hierarchical_count",
                    "cards::ard_mvsummary", "cards::ard_tabulate_rows",
                    "cardx::ard_tabulate_max")

# Does a method's function take fmt_fun?  A subject flag is
# cards::ard_tabulate_value(); code, a study's own function, no.  `form`:
# the method's (.method_form())
.takes_fmt_fun <- function(fn, form = "") {
  if (identical(form, "subjects")) fn <- "cards::ard_tabulate_value"
  if (startsWith(fn, "(") || !grepl("::", fn, fixed = TRUE)) return(FALSE)
  f <- .fn_lookup(fn)
  if (!is.function(f)) return(fn %in% .fmt_fun_known)
  if ("fmt_fun" %in% names(formals(f))) return(TRUE)
  m <- tryCatch(utils::getS3method(sub("^.*::", "", fn), "data.frame",
                                   optional = TRUE, envir = environment(f)),
                error = function(e) NULL)
  is.function(m) && "fmt_fun" %in% names(formals(m))
}

#' The R code that makes the study's ARD
#'
#' One cards / cardx call per analysis row, each result under a name of its
#' own (`.ard_<analysis_id>`) and tagged with its `output_id`, `analysis_id`
#' and `population_id` (`tag_ard()`), bound into one ARD named `ard`, each
#' report's rows saved to its own file (`save_ard()`:
#' `output/ard/report/<id>.rds`) and the study ARD collected from them
#' (`collect_ard()`: `output/ard/ard.rds`).  Only the
#' object named `ard` joins the study ARD: a report of several ARDs binds
#' them into it (`ard <- bind_items(.ard_a, .ard_b)`), and a report with
#' analyses that make no ARD (models only) stops (class
#' `tflspec_no_report_ard`).  The code runs from
#' the study folder, and reads as a person writes it: the tidyverse layout
#' (a call on one line when it fits in 80 characters, else an argument a
#' line), dplyr verbs for the data (`filter()`, `mutate()`, `select()`), and
#' a `custom` analysis's code: one expression as it is, with the program's
#' names in place of `data` and `population`; code of several expressions
#' (or one that assigns a name) as written, in a scope of its own,
#' `.ard_<id> <- local({ data <- <analysis data>; ... })`, so what it
#' assigns (`data$TRT01A <- `, a model) changes nothing of the program's.
#'
#' The data comes in three stages: the denominator (ADSL filtered to the
#' analysis set), the target subjects (the records joined to it), the target
#' records (the report's `where`, a `filter()` after the join).  The join is
#' `inner_join()` when the records take ADSL columns -- the `add` columns, and
#' the by / strata of the analyses that have a denominator (their own or
#' their method's: the denominator counts by them) -- the ADSL value
#' replacing the record's, else `semi_join()`.  In ADaM, columns copied from
#' ADSL should hold the same values, so they are aligned to the
#' denominator's ADSL values.  A column the population's
#' `derive` makes is not taken: a record's TRTA or APERIOD is its own (a
#' crossover's differs by record).  The analyses reading the same data share
#' one object, which takes the union of the ADSL columns they need.
#'
#' The formats (the method's and the row's `formats`, over each statistic's
#' default in [tfl_ard_statistics()]) are in the cards call itself, its
#' `fmt_fun` argument, where a reader sees them next to the statistics:
#' `fmt_fun = everything() ~ modifyList(fmt_default, list(mean = 2L))`, a
#' variable's own (`BMIBL:sd=3`) with its own list.  An integer is
#' that many decimals, `xx.x%` is `label_round(1, scale = 100)`,
#' `xx.x*1000` is `label_round(1, scale = 1000)`, `4s` (significant
#' digits) is `function(x) dplyr::na_if(rtfreporter::fmt_signif(x, 4L), "")` and
#' `pvalue` the program's `fmt_pvalue()` (`<0.001`, or 3 decimals by the
#' study's rounding);
#' a parameter's own (`PARAMCD:AUC:mean=2`, a nested key of the YAML's
#' `formats`, when the analysis's `by` has PARAMCD) is set after the format step,
#' `cards::update_ard_fmt_fun(filter = )` on that parameter's rows (see
#' [tfl_formats()]);
#' `cards::apply_fmt_fun()` then fills `stat_fmt`.  What takes no `fmt_fun`
#' gets the same formats after the call, from `fmt_ard()`: cardx's tests, CIs
#' and models, `cards::ard_stack_hierarchical()`, a study's own function,
#' `custom` code, `ard_pairwise()`, `ard_stack()`'s own rows (the by counts,
#' the total N), an analysis whose `args` gives `fmt_fun` or whose `post`
#' changes the ARD, a variable's own format for `ard_hierarchical()` or
#' `ard_tabulate_rows()`.  `stat_fmt` is the same either way.
#'
#' The functions the program calls -- `set_levels()`, `tag_ard()`,
#' `fmt_ard()`, `keep_stats()`, `fmt_pvalue()`, `save_ard()`, `collect_ard()` -- are
#' [tfl_helpers_code()]'s: the whole program (`part = "all"`) carries the ones it calls,
#' and a study keeps them in a file of its own, so its programs run without
#' tflspec.
#'
#' `part` gives a piece of it instead, for a program layout of one's own
#' (tflplanner writes one program per output that sources a shared setup):
#' `"setup"` is what every piece starts with -- `library(cards)`,
#' `library(dplyr)`, the computed statistics the analyses use
#' (`tfl_stats`) and each statistic's format (`fmt_default`); `"body"` is the analyses of
#' `output_id`, starting with `report_id <- "..."` and its code lists
#' (`cl_<variable>`), and ending in `ard <- ...` and, for one report with
#' `save = TRUE`, `save_ard(ard, report_id, ...)`.  `"data"` is one report's data alone: the datasets,
#' the analysis sets and the analysis data it reads (`ard.analysis_data`,
#' each made once under its `data_id`), what a figure's or a listing's
#' program starts with before its own steps read them by name.
#'
#' @param spec An [tfl_ard_spec()], or a study of the
#'   YAML spec ([tfl_read_study_spec()]): its data catalog and its reports'
#'   `ard.analysis_data` / `ard.analyses`, the reports in the TOC's order,
#'   its code lists the reports' own (when `codelists` is `NULL`).
#' @param output_id Only these outputs' analyses; `NULL` for all.
#' @param save `FALSE` leaves out the final `save_ard()` and `collect_ard()`.
#'   For one report's `"body"`, `TRUE` ends it in `save_ard(ard, ...)`
#'   (`ard` into the report's own file, with the definition's fingerprint),
#'   `FALSE` in `ard`.
#' @param part `"all"` (the whole program), `"setup"`, `"body"` or
#'   `"data"` (one report's data part).
#' @param data For `part = "data"`: the analysis data to make (their
#'   `data_id`s; the data they are made from come too); `NULL`: all the
#'   report's.
#' @param dir The study folder: the fingerprints saved with the ARD
#'   ([tfl_ard_spec_hash()]) read the study's own function files from it.
#' @param codelists The reports' code lists: a table definition (its
#'   `codelists` sheet) or a data frame with `output_id`, `variable`,
#'   `value`, `label` and `order`.  A code list is a report's: every row
#'   names its report (a blank `output_id` stops).  A report's rows of the
#'   variables its analyses read (`by`, `strata`, `variables`, and the
#'   names in `args`, `code` and `post`) count: the program writes them at
#'   its head, codes only (`cl_sex <- c("F", "M")`: no label is the ARD's,
#'   so a label-only change leaves the program and its fingerprint as they
#'   were), and puts them on
#'   the data the analyses read (`set_levels(SEX = cl_sex)`): each column a
#'   factor of the codes in the list's order -- the ARD holds `"F"`, not
#'   `"Female"`, and counts a level no record has (`n = 0`).  The factor is
#'   made after the analysis's filter, and its levels are narrowed to the
#'   values the filter's simple conditions leave.  A value the list does not
#'   have (not NA) stops the program.  An analysis's `where` on such a column
#'   is written in codes: a label stops it here (write `"F"` for
#'   `"Female"`).  The labels are applied by the report's table plan
#'   (`plan_labels`), not in the ARD.  In the study's program, each report's
#'   part reads its data again with its own.
#'   `NULL` (default): the data as read.
#' @inheritParams tfl_ard_spec
#' @return A character vector: the code, one element per line.
#' @export
tfl_ard_code <- function(spec, output_id = NULL, save = TRUE,
                          part = c("all", "setup", "body", "data"),
                          statistics = NULL, methods = NULL, dir = ".",
                          codelists = NULL, data = NULL) {
  .ard_code(spec, output_id = output_id, save = save, part = match.arg(part),
            statistics = statistics, methods = methods, dir = dir,
            codelists = codelists, data = data, asked = TRUE)
}

# tfl_ard_code() with `objects`: for `part = "data"`, the names of the
# report's own objects to make (its value and model items), `character()` none;
# NULL (the default): all of them, with the data rows they read.  Not
# exported: a session that has some of them already asks for the rest.
.ard_code <- function(spec, output_id = NULL, save = TRUE, part = "all",
                      statistics = NULL, methods = NULL, dir = ".",
                      codelists = NULL, data = NULL, objects = NULL, asked = FALSE) {
  # (the catalogs given, a study's copied standard's when not, before the
  # study's definition is read: its check of the rows' methods reads them too)
  if (inherits(spec, "tfl_study_spec")) {
    cg <- .study_catalogs(spec$dir, statistics, methods)
    statistics <- cg$statistics
    methods <- cg$methods
  }
  old <- .set_catalogs(statistics, methods)
  on.exit(options(old), add = TRUE)
  # a study of the YAML spec: its ARD definition and code lists from its
  # files (R/spec_ard.R)
  fns_by <- NULL
  # (the study folder, before `spec` is its ARD definition: `source` files are
  # read from it)
  study_dir <- if (inherits(spec, "tfl_study_spec") && length(spec$dir)) spec$dir
  if (inherits(spec, "tfl_study_spec")) {
    # (each report's template's series functions, for the writer's check of
    # a row's keys: .series_row_check_in())
    fns_by <- .series_fns_by_output(spec)
    st <- .ard_spec_of_study(spec, output_id = output_id, asked = asked)
    # (rows given with a `list` cell: made again from the study's lists, not
    # taken as given; one the study has not got stops)
    if (is.data.frame(codelists)) {
      codelists <- .cl_rows_from_study(codelists, spec$codelists %||% list(), "tfl_ard_code()", "stop")
    }
    spec <- st$spec
    codelists <- codelists %||% st$codelists
  }
  x <- .as_spec(spec, "ard", "tfl_ard_code")
  if (length(fns_by)) attr(x, "series_fns_by") <- fns_by
  a <- .item_attach(x, .records_expand(x, x$analyses))
  if (!is.null(output_id)) a <- a[a$output_id %in% output_id, , drop = FALSE]
  # written for its setup, which attaches cards and dplyr (not when
  # tfl_build_ard() runs it: every `pkg::` kept)
  if (!isTRUE(.ctx("plain_ns"))) {
    user <- .attached()
    old_att <- .ctx_set(list(user_attached = user,
                             attached = union(user, c(.ard_pkgs, .ard_base_pkgs))))
    on.exit(.ctx_set(old_att), add = TRUE)
  }
  if (part == "setup") {
    # the statistics the analyses use (as the whole program's setup): a
    # setup written again on every save keeps up with them
    return(.drop_attached_ns(.ard_common_lines(unlist(lapply(a$statistics, .split_bar)), x)))
  }
  # a figure none of whose items makes an ARD has no part in the study's
  # (SR1204): no lines of it, no file of it
  if (part != "data" && length(x$no_ard)) {
    asked <- a$output_id
    a <- a[!a$output_id %in% x$no_ard, , drop = FALSE]
    if (part == "body" && length(asked) && !nrow(a)) {
      return(sprintf("# %s: a figure with no analysis that makes an ARD: nothing joins the study ARD",
                     unique(asked)))
    }
  }
  # each report's code lists, of the variables its analyses read
  lv <- .codelist_levels_by(codelists, a)
  .check_where_labels(a, lv)
  .check_strat_weights(a, lv)
  # (the ARD program takes the codes only: the labels are the report
  # program's, plan_labels())
  lv_full <- .levels_less_rows(x, lv)
  lv <- if (!is.null(lv)) lapply(lv_full, .codelist_codes_only)
  # (what complete_hierarchy() in `post` is written with: the lists and
  # their `under`)
  attr(x, "levels") <- lv
  attr(x, "under") <- .codelist_under_by(codelists, a)
  if (part == "data") {
    if (length(output_id) != 1L) {
      .ard_stop("tfl_ard_code(part = \"data\") is one report's data: give its `output_id`.")
    }
    # (and the report's lists no analysis reads: a figure draws from the data)
    all <- .data_levels(x, codelists, output_id)
    levels <- c(lv_full[[output_id]], all[setdiff(names(all), names(lv_full[[output_id]]))])
    return(.drop_attached_ns(.ard_data_part(x, output_id, data = data, levels = levels, items = a,
                                            objects = objects)))
  }
  own_src <- function() {
    .source_files_code(.fp_path(.split_bar(.study_value(x, "source", NA))), study_dir %||% dir)
  }
  if (part == "body") {
    # one report's: its ARD into the study's, with its definition's
    # fingerprint
    sv <- if (save && length(unique(a$output_id)) == 1L) {
      list(comment = c("# the report's ARD into its own file, with the fingerprint of its",
                       "# definition (tfl_ard_spec_hash())"),
           args = list(definition = q(.ard_output_hash(x, a$output_id[1L], dir,
                                                         codelists))))
    }
    body <- .qualify_ns(.ard_body_lines(x, a, lv, save = sv), own_src())
    out <- .drop_attached_ns(body)
    attr(out, "data_names") <- attr(body, "data_names")
    return(out)
  }
  stats_used <- unlist(lapply(a$statistics, .split_bar))
  body <- .qualify_ns(.ard_body_lines(x, a, lv), own_src())
  tail <- if (save) {
    ids <- unique(a$output_id)
    hashes <- vapply(ids, function(id) .ard_output_hash(x, id, dir, codelists), "")
    # (a study of no analysis: no definitions)
    defs <- if (length(ids)) {
      paste0("  ", encodeString(ids, quote = "`"), " = ", q(unname(hashes)),
             c(rep(",", length(ids) - 1L), ""))
    }
    c(paste0("# each report's ARD into its own file (", .layout_dir("ard"), "/report/<id>.rds), with"),
      "# the fingerprint of its definition (tfl_ard_spec_hash()); then the study",
      paste0("# ARD collected from those files (", .layout_dir("ard"), "/ard.rds)"),
      "definitions <- c(", defs, ")",
      "for (id in names(definitions)) {",
      "  save_ard(ard[ard$output_id == id, , drop = FALSE], id, definition = definitions[[id]])",
      "}",
      "collect_ard(names(definitions))")
  }
  # (with the functions the program calls, and those they call: a study keeps
  # them all in a file of its own, tfl_helpers_code(); one the program does
  # not call is not in it)
  # (and the study's own function files, `source`: they run in the program
  # and may call a helper the body does not; one that cannot be read leaves
  # the whole helper file in)
  src <- own_src()
  used <- if (!is.null(src)) {
    .fig_helpers_carried(c(.ard_common_lines(stats_used, x), body, tail, src))
  } else {
    .study_helper_fns()
  }
  code <- c(
    "# The study's ARD, made from its ARD definition.  Run from the study folder.",
    paste0("# Generated by tflspec ", .pkg_version("tflspec"),
           ", ", format(Sys.Date())),
    .needs_lines(body),
    "",
    .ard_common_lines(stats_used, x, helpers = .study_helper_blocks(used)),
    body, tail)
  .drop_attached_ns(c(code, ""))
}

# A fingerprint of what makes an output's ARD: its analysis rows and the
# data, populations and study keys they use.  A built ARD whose fingerprint
# differs from the definition's now is outdated.
#' A fingerprint of one output's ARD definition
#'
#' The md5 of what makes an output's ARD: its analysis rows and the data,
#' populations and study keys they use, and the content of the study's own
#' function files (the study key `source`; a file not there counts as
#' `"missing"`).  An ARD built from a definition whose fingerprint differs
#' from the one now is outdated.  A column blank in every analysis row of
#' the output does not count, so a column added to the definition later
#' leaves the fingerprints as they were.  The format sets the analyses
#' name count too.  The study key `adam_levels`
#' (study.yml's `settings: adam_levels`, which [tfl_sheets_from_spec()] puts
#' on the `study` sheet when it is not `none`) counts: `define_xml` or
#' `define_spec` gives another fingerprint than `none`, the default.
#' Under `define_xml` or `define_spec`, the study's ADaM metadata (`spec$adam_meta`, which a
#' YAML study's ARD definition carries: [tfl_read_study_spec()]'s
#' `adam_meta` for the study's datasets) counts too, for the datasets the
#' output reads: each variable it maps and the codes it puts on it, in
#' order.  A study whose adam_meta maps none of them keeps its fingerprints.
#'
#' The fingerprint is the same on every platform, in every locale and at
#' every console width: its text is a fixed serialisation of the values (not
#' their printed form), hashed as UTF-8 bytes with `\n` line ends; the
#' analyses are in the C locale's order of `analysis_id`; a function file
#' is read with its line ends as `\n` (checked out as CRLF or LF, the same
#' file) and its path with `/` (`R\fns.R` and `R/fns.R` the same file).
#'
#' @param spec An [tfl_ard_spec()].
#' @param output_id The `output_id` of one output.
#' @param dir The study folder, which `source` files are relative to.
#' @param codelists As [tfl_ard_code()]: they change the ARD, so they are
#'   part of the fingerprint (only when there are some): their codes, order
#'   and `under`, not their labels.
#' @return A single string.
#' @export
tfl_ard_spec_hash <- function(spec, output_id, dir = ".", codelists = NULL) {
  .ard_output_hash(spec, output_id, dir, codelists)
}

.ard_output_hash <- function(spec, output_id, dir = ".", codelists = NULL) {
  a <- spec$analyses[spec$analyses$output_id %in% output_id, , drop = FALSE]
  # (ANY_RECORD, the subjects with a record, is added by tflspec's own build from the
  # report's other rows and is no part of the definition: an ARD built in the R
  # console and the app's, whose definition has none, have one fingerprint)
  a <- a[!a$analysis_id %in% .any_record_id, , drop = FALSE]
  # (`by` "(none)", no columns said so, is none: tfl_ard_spec() reads it so,
  # and a definition read by it and one not yet read have one fingerprint)
  if ("by" %in% names(a)) a$by[trimws(a$by) %in% "(none)"] <- NA_character_
  a <- a[vapply(a, function(v) !all(is.na(v)), NA)]
  # (a path with `/` for `\`, a file with its line ends as \n: R/fingerprint.R)
  src <- .fp_path(.split_bar(.study_value(spec, "source", NA)))
  src_md5 <- vapply(src, function(f) {
    p <- file.path(dir, f)
    if (file.exists(p)) .fp_file_md5_kept(p) else "missing"
  }, "")
  # (the data rows as the build reads them, shaped: a blank `subjects_in` beside
  # adsl_sub is adsl_sub (SR0237), `none` is blank: not one fingerprint for
  # the two; a sheet shaped by the mark stays as it is)
  if (!isTRUE(attr(spec, "tflspec_subjects_in"))) spec$analysis_data <- .ard_spec_shaped(spec)$analysis_data
  ad <- .adata_of(.adata_sheet(spec), output_id)
  ad <- ad[ad$data_id %in% .adata_used(ad, a), , drop = FALSE]
  # a column added since (subjects_in, keep) blank in every row does not count
  later <- c("subjects_in", "subjects_by", "arrange", "keep", "code", "then", "join", "levels", "new_id")
  ad <- ad[setdiff(names(ad), later[vapply(later, function(cn) all(is.na(ad[[cn]])), NA)])]
  pops <- spec$populations[spec$populations$population_id %in%
                             c(a$population_id, ad$population_id), , drop = FALSE]
  # (with the datasets their `then:` reads)
  dss <- spec$datasets[spec$datasets$dataset %in%
                         .datasets_read(spec$datasets, c(a$dataset, pops$dataset, ad$from)), , drop = FALSE]
  # (a dataset without R of its own: the text it always had, so no ARD is out of date)
  dss$derive <- rep(NA_character_, nrow(dss))
  if (all(is.na(dss$then))) dss$then <- NULL
  # (adam_levels: one line when levels go on -- the same for define_xml and
  # define_spec, whose levels both come from adam_meta; none, the default,
  # none: a study that does not say it keeps its fingerprints)
  st <- spec$study
  if (is.data.frame(st) && "key" %in% names(st)) {
    st <- st[!st$key %in% "adam_levels", , drop = FALSE]
    if ("value" %in% names(st)) {
      st$value[st$key %in% "source"] <- .fp_path(st$value[st$key %in% "source"])
    }
  }
  al <- .adam_levels_check(.study_value(spec, "adam_levels", NA), "study key adam_levels")
  .fp_md5(c(
    .fp_lines(as.list(a[order(a$analysis_id %||% character(), method = "radix"), , drop = FALSE]), "analyses"),
    if (nrow(ad)) .fp_lines(as.list(ad), "data"),
    .fp_lines(as.list(pops), "populations"),
    .fp_lines(as.list(dss[setdiff(names(dss), "level")]), "datasets"),
    .fp_lines(as.list(st), "study"),
    if (!identical(al, "none")) "adam_levels: applied",
    # (the format sets the analyses name, their values: a set changed
    # makes the ARD out of date; none, none)
    .fmtset_hash_lines(spec, a),
    # (adam_meta: the levels study$adam puts on the datasets read)
    if (!identical(al, "none")) .adam_meta_hash_lines(spec$adam_meta, dss$dataset),
    if (length(src)) paste(src, src_md5),
    # the code lists, only when there are some: a study without
    # keeps the fingerprints it had (their codes and order only:
    # a label-only change leaves the ARD up to date)
    if (length(lv <- .codelist_codes_only(
      .codelist_levels(codelists, output_id, .ard_read_vars(.item_attach(spec, a))))))
      .fp_lines(lv, "codelists"),
    # (the lists taken by a variable's name, not written by the report: strict
    # or open changes the ARD, SR1546)
    if (length(lv) && any(op <- vapply(lv, function(cl) isTRUE(attr(cl, "open")), NA)))
      paste("open:", paste(names(lv)[op], collapse = ", ")),
    if (length(lv) && any(dr <- vapply(lv, function(cl) isTRUE(attr(cl, "drop_empty")), NA)))
      paste("drop_empty:", paste(names(lv)[dr], collapse = ", ")),
    # (and their `under`, only when some value has one)
    if (length(un <- .codelist_under(codelists, output_id,
                                     .ard_read_vars(.item_attach(spec, a)))))
      .fp_lines(un, "under"),
    # an analysis whose ARD relevel_ard() puts in the lists'
    # order (an ARD made before it is made again; ": codes"
    # since it matches a named list's codes, not its labels)
    # (the rows that read a code list's column asked first; the series'
    # methods read once, tflplanner#1207)
    if (length(lv) && local({
      mk <- NULL
      any(vapply(seq_len(nrow(a)), function(i) {
        ai <- a[i, , drop = FALSE]
        any(names(lv) %in% .ard_read_vars(ai)) &&
          !.ard_keeps_order(ai, keys = mk %||% (mk <<- .series_part("methods")))
      }, NA))
    }))
      "relevel_ard: codes"))
}

#' Make the study's ARD from its definition
#'
#' Runs [tfl_ard_code()] from the study folder: the ARD is exactly what the
#' code gives.  An analysis whose call stops with an error stops the build,
#' and the error names it.  When `spec` is a study and `output_id` is `NULL`, a report
#' whose template cannot be filled in does not stop the others: they are
#' built first, then the function stops and names the reports left out.
#'
#' @inheritParams tfl_ard_code
#' @param dir The study folder (the code's working directory).
#' @return The ARD (with `output_id`, `analysis_id`, `population_id`),
#'   invisibly; with `save`, also written to the study's `output/ard/` folder
#'   (`output/ard/report/<report id>.rds`, as the program saves it, and the
#'   study ARD collected from those files, `output/ard/ard.rds`).
#' @export
tfl_build_ard <- function(spec, dir = ".", output_id = NULL, save = TRUE,
                      statistics = NULL, methods = NULL, codelists = NULL) {
  .ard_build(spec, dir = dir, output_id = output_id, save = save,
             statistics = statistics, methods = methods, codelists = codelists)
}

# tfl_build_ard() with `sheets`: the study's sheets (tfl_sheets_from_yaml()),
# when the caller has read them already (tfl_fill_widths() builds many
# reports' ARD from one reading).  Not exported: tfl_build_ard() keeps its
# arguments.  A YAML study's ARD definition is read once for the call: the
# program and the note on the optional variables both use it.
.ard_build <- function(spec, dir = ".", output_id = NULL, save = TRUE,
                       statistics = NULL, methods = NULL, codelists = NULL,
                       sheets = NULL) {
  # a build of all the reports: those whose template cannot be filled in are
  # left out, the others are made, and the left out are named at the end
  if (inherits(spec, "tfl_study_spec") && is.null(output_id)) {
    r <- tryCatch(.ard_build(spec, dir, output_id = NA_character_, save = save, statistics = statistics,
                             methods = methods, codelists = codelists, sheets = sheets),
                  tflspec_not_expanded = identity)
    if (inherits(r, "tflspec_not_expanded")) {
      good <- setdiff(names(tfl_read_outputs(spec$dir, skip_bad = TRUE)), names(r$bad))
      if (length(good)) {
        .ard_build(spec, dir, output_id = good, save = save, statistics = statistics,
                   methods = methods, codelists = codelists, sheets = sheets)
      }
      stop(r)
    }
    return(r)
  }
  if (identical(output_id, NA_character_)) output_id <- NULL
  # run where nothing is attached and no folder variable is defined
  # (and where the program reads its data itself: the study's setup file is
  # not run)
  old <- .ctx_set(list(paths = NULL, attached = NULL, plain_ns = TRUE, study_setup = FALSE))
  on.exit(.ctx_set(old), add = TRUE)
  # (the program's setup sets the study's rounding, cards' and rtfreporter's;
  # put back as they were, or the next study in the session has them)
  old_cr <- options("cards.round_type", "rtfreporter.rounding")
  on.exit(options(old_cr), add = TRUE)
  # (the catalogs given, a study's copied standard's when not, before the
  # study's definition is read: its check of the rows' methods reads them
  # too; the program below is written with the same)
  if (inherits(spec, "tfl_study_spec")) {
    cg <- .study_catalogs(spec$dir, statistics, methods)
    statistics <- cg$statistics
    methods <- cg$methods
  }
  old_cat <- .set_catalogs(statistics, methods)
  on.exit(options(old_cat), add = TRUE)
  # a study of the YAML spec: its ARD definition and code lists from its
  # files, once (tfl_ard_code() would read them again, and so would the note)
  ard <- spec
  if (inherits(spec, "tfl_study_spec")) {
    st <- .ard_spec_of_study(spec, output_id = output_id, sheets = sheets, asked = TRUE)
    ard <- st$spec
    # (rows given with a `list` cell: the study's lists', as tfl_ard_code())
    if (is.data.frame(codelists)) {
      codelists <- .cl_rows_from_study(codelists, spec$codelists %||% list(), "tfl_build_ard()", "stop")
    }
    codelists <- codelists %||% st$codelists
  }
  code <- tfl_ard_code(ard, output_id = output_id, save = save,
                        statistics = statistics, methods = methods, dir = dir,
                        codelists = codelists)
  # (a package the code needs: said before the data are read)
  .needs_stop(code)
  owd <- setwd(dir)
  on.exit(setwd(owd), add = TRUE)
  # (the packages the program attaches found around it, whether or not the
  # session has attached them, as a report's own code has them: #1057)
  e <- new.env(parent = .own_code_parent(dir = dir))
  # (the series' own functions an analysis calls, as study_setup.R's
  # source() loop defines them for the program)
  .ard_series_fns_eval(spec, e)
  # (a stop in an analysis's call names the analysis: the cards or model
  # message alone does not say which of the report's analyses to fix)
  tryCatch(.eval_study_code(code, e, spec, ".", output_id = output_id), error = function(err) {
    at <- if (!inherits(err, "tflspec_empty_data")) .ard_stopped_at(code, e)
    if (is.null(at)) stop(err)
    .ard_stop(sprintf(paste0("analysis %s: %s\n  (its call in the ARD program stopped: look at the ",
                             "analysis's `method`, `by`, `variables` and `args`)%s"),
                      at, conditionMessage(err), .ard_no_value_hint(conditionMessage(err))))
  })
  .ard_optional_note(ard, e, output_id)
  invisible(e$ard)
}

# A categorical variable with no value in the data (cards: "Column "X" is
# all missing and cannot be tabulated"): its values can only come from a
# code list (spec 3-9-14, a table of no record).  "" for any other stop.
.ard_no_value_hint <- function(msg) {
  m <- regmatches(msg, regexec("Column \"([^\"]+)\" is all missing and cannot b[ey] tabulated", msg))[[1L]]
  if (length(m) < 2L) return("")
  sprintf(paste0("\n  %s has no value in the data: give it a code list (the study's codelists, or ",
                 "the report's `codelists:`), so that its rows are known with no record."), m[2L])
}

# The analysis an ARD program stopped in, by its `# <id>` line, or NULL: the
# first top-level object of the program not made is the one it stopped
# making; an analysis's is `.ard_<id>` (a data step's, a dataset read:
# none, NULL)
.ard_stopped_at <- function(code, env) {
  lines <- unlist(strsplit(paste(as.character(code), collapse = "\n"), "\n", fixed = TRUE))
  id <- NA_character_
  for (ln in lines) {
    if (grepl("^# [^ (]", ln)) {
      id <- sub("^# ([^:]+)(:.*)?$", "\\1", ln)
      next
    }
    m <- regmatches(ln, regexec("^([A-Za-z.][A-Za-z0-9._]*) <-", ln))[[1L]]
    if (!length(m)) next
    if (!exists(m[2L], envir = env, inherits = FALSE)) {
      return(if (startsWith(m[2L], ".ard_") && !is.na(id)) trimws(id))
    }
    id <- NA_character_
  }
  NULL
}

# The optional variables (analyses' `optional: TRUE`) the data did not
# have, said once the program has run: the analysis data it read is there
.ard_optional_note <- function(spec, e, output_id = NULL) {
  if (inherits(spec, "tfl_study_spec")) spec <- .ard_spec_of_study(spec, output_id = output_id)$spec
  a <- tryCatch(.as_spec(spec, "ard", "tfl_build_ard")$analyses, error = function(err) NULL)
  if (is.null(a) || is.null(a$optional)) return(invisible())
  if (!is.null(output_id)) a <- a[a$output_id %in% output_id, , drop = FALSE]
  for (i in which(vapply(a$optional, function(x) isTRUE(.ard_yes(x)), NA))) {
    d <- e[[a$data[i] %||% NA_character_]] %||% e[[tolower(a$dataset[i] %||% "")]]
    if (!is.data.frame(d)) next
    gone <- setdiff(.split_bar(a$variables[i]), names(d))
    if (length(gone)) {
      message(sprintf("%s / %s: %s not in the data; left out (a template's default).",
                      a$output_id[i], a$analysis_id[i], paste(gone, collapse = ", ")))
    }
  }
  invisible()
}

#' One output's part of the study ARD
#'
#' @param ard The study ARD ([tfl_build_ard()]).
#' @param output_id The `output_id` of the output (or several).  One the ARD
#'   does not have is an error.
#' @return Its rows, without the columns `output_id`, `analysis_id` and
#'   `population_id`: what [rtfreporter::normalize_ard()] takes.
#' @export
tfl_ard_for <- function(ard, output_id) {
  if (!is.data.frame(ard) || !"output_id" %in% names(ard)) {
    .ard_stop(sprintf(
      "tfl_ard_for(): `ard` must be a study ARD (tfl_build_ard()), with an output_id column; got %s.",
      .what(ard)))
  }
  have <- unique(stats::na.omit(ard$output_id))
  miss <- setdiff(output_id, have)
  if (length(miss)) {
    .ard_stop(sprintf(
      "tfl_ard_for(): the ARD has no output %s.\n  It has: %s.",
      paste(encodeString(miss, quote = "'"), collapse = ", "),
      if (length(have)) paste(have, collapse = ", ") else "(none)"))
  }
  d <- ard[ard$output_id %in% output_id, , drop = FALSE]
  d[setdiff(names(d), c("output_id", "analysis_id", "population_id"))]
}

#' An analysis as R: the code of a custom analysis
#'
#' The call an analysis row of the definition stands for, written as the
#' `code` of a `custom` analysis (where `data` and `population` are the
#' analysis's data and analysis set), with the formats its method gives by
#' default written out.  To write an analysis that the columns cannot
#' express, start from this code: it gives the same ARD.  Keep the R in the
#' definition; the program written from it is not edited.
#'
#' @param spec A `tfl_ard_spec` (or the list of its sheets).
#' @param output_id,analysis_id The `output_id` and `analysis_id` of one
#'   analysis.  Stops when there is no such row.
#' @return A list: `code` (the R; `NA` for an analysis that runs others
#'   inside it, or one run inside another), `formats` (the row's `formats`
#'   with its method's defaults, as the column writes them; `NA` for none),
#'   `method` (`"custom"`).  For an analysis that is `custom` already, `code`
#'   and `formats` are the row's own.
#' @export
tfl_ard_as_custom <- function(spec, output_id, analysis_id) {
  x <- spec
  a <- x$analyses
  i <- which(a$output_id %in% output_id & a$analysis_id %in% analysis_id)
  if (length(i) != 1L) {
    stop("tfl_ard_as_custom(): no analysis ", output_id, " / ", analysis_id, ".",
         call. = FALSE)
  }
  r <- a[i, , drop = FALSE]
  par <- a$parent %||% rep(NA_character_, nrow(a))
  none <- list(code = NA_character_, formats = NA_character_, method = "custom")
  if (!is.na(par[i]) || any(!is.na(par) & par == analysis_id & a$output_id == output_id)) {
    return(none)
  }
  if (identical(r$method, "custom")) {
    return(list(code = r$code, formats = r$formats, method = "custom"))
  }
  subj <- .subject_key(x)
  x$analysis_data <- .adata_of(.adata_sheet(x), output_id)
  d <- .data_col(r)
  if (!is.na(d)) r$population_id <- .adata_pop(x$analysis_data, d)
  keys <- tfl_ard_methods()
  pid <- r$population_id
  pop <- if (!is.na(pid)) paste0("pop_", .r_name(pid))
  given <- c(.args_given(r$args), if (!is.na(r$strata)) "strata",
             if (!is.na(r$denominator)) "denominator")
  has <- function(arg) arg %in% given
  den <- .den_code(r$denominator, x, pop, subj, population = "population", by = r$by, r = r)
  body <- .analysis_body(r, keys, subj, has, den)
  k <- .method_key(r$method, keys)
  fmt <- .analysis_fmt(r, keys, x, k)
  fmt <- if (!length(fmt)) NA_character_ else
    paste(ifelse(is.na(fmt), names(fmt), paste0(names(fmt), "=", fmt)), collapse = " | ")
  list(code = body, formats = fmt, method = "custom")
}

# In study$adam a blank is NA (blank_as_na()), so a test for a blank text
# (`X == ""`, `X != ""`, `nzchar(X)`) in an R field of the definition finds
# nothing there: one note a place, `<id> / <field>: <text>: in study$adam a
# blank is NA -- write is.na(X)` (`!is.na(X)` for `!= ""` and `nzchar(X)`).
# The fields: populations where / derive, records where, datasets then,
# analysis data where / derive / code / then, analyses where / post / code.
.blank_text_notes <- function(x) {
  id <- function(d) {
    if (!is.null(d$data_id)) paste(d$output_id, d$data_id, sep = " / ") else if (!is.null(d$analysis_id))
      paste(d$output_id, d$analysis_id, sep = " / ") else if (!is.null(d$record_id)) d$record_id else
      if (!is.null(d$population_id)) d$population_id else d$dataset
  }
  sheets <- list(
    list(x$populations, c("where", "derive")), list(x$records, "where"),
    list(x$datasets, "then"), list(.adata_sheet(x), c("where", "derive", "code", "then")),
    list(x$analyses, c("where", "post", "code")))
  out <- character()
  for (s in sheets) {
    d <- s[[1L]]
    if (!is.data.frame(d) || !nrow(d)) next
    tag <- id(d)
    for (f in intersect(s[[2L]], names(d))) {
      for (i in which(!is.na(d[[f]]))) {
        for (m in .blank_text_found(d[[f]][i])) {
          out <- c(out, sprintf("%s / %s: %s: in study$adam a blank is NA -- write %s",
                                tag[i], f, m[[1L]], m[[2L]]))
        }
      }
    }
  }
  unique(out)
}

# The notes for the entries of a YAML study's own files (a list of lists: a
# report's analysis data or analyses, the study's populations ...), as one
# line each: `<id> / <field>: <text>: in study$adam ...`; `tag`: each entry's
# place, `fields`: the R fields
.blank_entry_notes <- function(entries, fields, tag = function(e) as.character(e$id %||% NA)[1L]) {
  out <- character()
  for (e in entries) {
    for (f in intersect(fields, names(e))) {
      v <- e[[f]]
      if (!is.character(v) || length(v) != 1L || is.na(v)) next
      for (m in .blank_text_found(v)) {
        out <- c(out, sprintf("%s / %s: %s: in study$adam a blank is NA -- write %s",
                              tag(e), f, m[[1L]], m[[2L]]))
      }
    }
  }
  out
}

# The tests for a blank text in an R text: a list of c(the text, what to write)
.blank_text_found <- function(txt) {
  col <- "([A-Za-z.][A-Za-z0-9._$]*(?:\\([^()]*\\))?)"
  q <- "(?:\"\"|'')"
  found <- function(pat, fun) {
    hits <- regmatches(txt, gregexpr(pat, txt, perl = TRUE))[[1L]]
    lapply(hits, function(h) c(h, fun(regmatches(h, regexec(pat, h, perl = TRUE))[[1L]])))
  }
  isna <- function(v, neg) paste0(if (neg) "!" else "", "is.na(", v, ")")
  c(found(paste0(col, "\\s*(==|!=)\\s*", q),
          function(g) isna(g[2L], g[3L] == "!=")),
    found(paste0(q, "\\s*(==|!=)\\s*", col),
          function(g) isna(g[3L], g[2L] == "!=")),
    found("(!?)\\s*nzchar\\(\\s*([^()]*?)\\s*\\)",
          function(g) isna(g[3L], g[2L] != "!")))
}

# An analysis's condition runs on its data after the code lists are put on
# it (set_levels()): a listed variable's values are its codes there, as in
# the ADaM data.  A condition that names a value that is a label of the
# variable's list, not one of its codes (SEX == "Female" where F is Female),
# would keep no row: it stops, and says the code to write.
.check_where_labels <- function(a, levels) {
  if (!length(levels)) return(invisible(NULL))
  for (i in which(!is.na(a$where))) {
    lv <- levels[[a$output_id[i]]]
    if (!length(lv)) next
    bad <- .where_labels_not_codes(a$where[i], lv)
    if (length(bad)) {
      .ard_stop(sprintf(paste0(
        "%s / %s: `where` is `%s`, but the analysis's data hold the code ",
        "lists' codes, not their labels -- %s."),
        a$output_id[i], a$analysis_id[i], a$where[i],
        paste(sprintf("%s: write %s for %s", names(bad),
                      encodeString(vapply(bad, `[[`, "", "code"), quote = "\""),
                      encodeString(vapply(bad, `[[`, "", "label"), quote = "\"")),
              collapse = "; ")))
    }
  }
  invisible(NULL)
}

# The values a condition compares a listed variable with that are a label of
# its list and no code of it: a list of list(code =, label =), named by the
# variable
.where_labels_not_codes <- function(where, lv) {
  out <- list()
  for (m in .where_compares(where)) {
    cl <- lv[[m$var]]
    if (is.null(names(cl))) next
    for (lab in unique(m$values[m$values %in% unname(cl) & !m$values %in% names(cl)])) {
      out[[length(out) + 1L]] <- stats::setNames(
        list(list(code = names(cl)[match(lab, unname(cl))], label = lab)), m$var)
    }
  }
  out <- unlist(out, recursive = FALSE)
  out[!duplicated(paste(names(out), vapply(out, `[[`, "", "label")))]
}

# ---- named values (sheet `objects`) ------------------------------------------

# the sheet, in shape (none: no rows)
.objects_sheet <- function(x) {
  .normalize_ard_sheet(x$objects %||% data.frame(), "objects")
}

# The lines that make named values: `id <- code`, its label a comment above
.objects_lines <- function(ob) {
  if (is.null(ob) || !nrow(ob)) return(character())
  unlist(lapply(seq_len(nrow(ob)), function(i) c(
    if (!is.na(ob$label[i])) sprintf("# %s: %s", ob$object_id[i], ob$label[i]),
    sprintf("%s <- %s", ob$object_id[i], ob$code[i]))))
}

# The sheet's problems: an id that is not an R name of its own, no code, code
# that is not R, an id given twice in one scope or that is a dataset's or a
# population's name in the program
.objects_problems <- function(x) {
  ob <- .objects_sheet(x)
  pr <- list(.spec_problems_empty())
  if (!nrow(ob)) return(pr[[1L]])
  add <- function(i, field, message) {
    pr[[length(pr) + 1L]] <<- .spec_problem(message, "objects", ob$output_id[i],
                                            if (is.na(ob$object_id[i])) "" else ob$object_id[i], field)
  }
  taken <- c(.r_name(x$datasets$dataset %||% character()),
             paste0("pop_", .r_name(x$populations$population_id %||% character())))
  scope <- ifelse(is.na(ob$output_id), "", ob$output_id)
  for (i in seq_len(nrow(ob))) {
    id <- ob$object_id[i]
    if (is.na(id)) { add(i, "object_id", sprintf("objects row %d: an object_id", i)); next }
    if (make.names(id) != id) add(i, "object_id", sprintf(
      "object %s: the name is an R name (letters, digits, . and _, a letter first)", id))
    if (id %in% taken) add(i, "object_id", sprintf(
      "object %s: the program's name of a dataset or a population; name it otherwise", id))
    if (is.na(ob$code[i])) add(i, "code", sprintf("object %s: its code (R, the value)", id))
    else if (inherits(tryCatch(parse(text = ob$code[i]), error = function(e) e), "error")) {
      add(i, "code", sprintf("object %s: the code is not R: %s", id, ob$code[i]))
    }
  }
  dup <- duplicated(paste(scope, ob$object_id)) & !is.na(ob$object_id)
  # (a report's value of the study's name)
  dup <- dup | (!is.na(ob$output_id) & ob$object_id %in% ob$object_id[is.na(ob$output_id)])
  for (i in which(dup)) add(i, "object_id", sprintf(
    "object %s: named twice (a report's object may not take a study object's name)", ob$object_id[i]))
  do.call(rbind, pr)
}

# An analysis set's data was pop_<id> in the program; it is <dataset>_sub
# now (numbered from a report's second: adsl_sub2).  R a cell writes with
# the old name stops here, saying the new one, rather than failing as the
# program runs.
.old_pop_names_problems <- function(x) {
  pops <- x$populations
  if (is.null(pops) || !nrow(pops)) return(.spec_problems_empty())
  old <- paste0("pop_", .r_name(pops$population_id))
  rx <- paste0("(^|[^A-Za-z0-9._])(", paste(gsub(".", "\\.", old, fixed = TRUE), collapse = "|"),
               ")($|[^A-Za-z0-9._])")
  cols <- list(analysis_data = c("where", "derive", "code"),
               analyses = c("where", "args", "post", "code"),
               objects = "code")
  pr <- list(.spec_problems_empty())
  for (sh in names(cols)) {
    d <- if (identical(sh, "objects")) .objects_sheet(x) else
      if (identical(sh, "analysis_data")) .adata_sheet(x) else x[[sh]]
    if (is.null(d) || !nrow(d)) next
    idc <- c(analysis_data = "data_id", analyses = "analysis_id", objects = "object_id")[[sh]]
    for (cn in intersect(cols[[sh]], names(d))) {
      for (i in which(!is.na(d[[cn]]) & grepl(rx, d[[cn]]))) {
        w <- sub(paste0("^.*?", rx, ".*$"), "\\2", d[[cn]][i], perl = TRUE)
        k <- match(w, old)
        new <- paste0(.r_name(pops$dataset[k]), "_sub")
        pr[[length(pr) + 1L]] <- .spec_problem(sprintf(paste(
          "%s%s: `%s` writes %s, a name the ARD program no longer has: the population %s's",
          "data is %s now (%s2, %s3 ... from the second a report reads of %s); write that"),
          if (is.na(d$output_id[i] %||% NA)) "" else paste0(d$output_id[i], " / "),
          d[[idc]][i] %||% sh, cn, w, pops$population_id[k], new, new, new, pops$dataset[k]),
          sh, d$output_id[i] %||% NA_character_, d[[idc]][i] %||% "", cn)
      }
    }
  }
  do.call(rbind, pr)
}

#' The data each analysis reads, by its name in the ARD program
#'
#' The names [tfl_ard_code()] gives the data it makes itself: an analysis
#' set's (`adsl_sub`) and an analysis's own records (`adae_sub`), numbered
#' from a report's second of a dataset (`adsl_sub2`); an analysis data a
#' person named (`data_id`) by its name; a dataset read as it is by the
#' dataset's.  For a screen that shows what an analysis reads under the
#' program's name, without writing the rule again.
#'
#' @inheritParams tfl_ard_code
#' @return A data frame: `output_id`, `analysis_id` (an analysis that runs
#'   inside another -- a stack's, a strata's -- is not listed: it reads its
#'   parent's), `data` (the name; `"NULL"` for an analysis that reads none,
#'   or that reads another item's object, its `from`).
#' @examples
#' tfl_ard_data_names(tfl_ard_spec_template())
#' @export
tfl_ard_data_names <- function(spec, output_id = NULL, codelists = NULL) {
  code <- tfl_ard_code(spec, output_id = output_id, save = FALSE, part = "body",
                       codelists = codelists)
  dn <- attr(code, "data_names")
  if (is.null(dn)) {
    dn <- data.frame(output_id = character(), analysis_id = character(),
                     data = character(), stringsAsFactors = FALSE)
  }
  dn
}

# ---- named sets of records (sheet `records`) --------------------------------

# the sheet, in shape (none: no rows)
.records_sheet <- function(x) {
  .normalize_ard_sheet(x$records %||% data.frame(), "records")
}

# Two conditions, both: each in parentheses when it has an `|` at its top
.cond_both <- function(a, b) {
  if (is.na(a)) return(b)
  if (is.na(b)) return(a)
  wrap <- function(w) {
    e <- tryCatch(str2lang(w), error = function(err) NULL)
    if (is.call(e) && as.character(e[[1L]]) %in% c("|", "||")) sprintf("(%s)", w) else w
  }
  paste(wrap(a), "&", wrap(b))
}

# The analyses with their records read: an analysis naming a set of records
# reads its dataset, under its condition and then the analysis's own
.records_expand <- function(x, a) {
  rec <- .records_sheet(x)
  r <- a$records %||% rep(NA_character_, nrow(a))
  for (i in which(!is.na(r))) {
    k <- match(r[i], rec$record_id)
    if (is.na(k)) next
    a$dataset[i] <- rec$dataset[k]
    a$where[i] <- .cond_both(rec$where[k], a$where[i])
  }
  a
}

# The sheet's problems, and the analyses' `records`: an id once, a dataset
# of the definition, a condition that is R; an analysis's records one of
# the sheet's, and not with a `dataset` or `data` of its own
.records_problems <- function(x) {
  rec <- .records_sheet(x)
  pr <- list(.spec_problems_empty())
  add <- function(sheet, out, row, field, message) {
    pr[[length(pr) + 1L]] <<- .spec_problem(message, sheet, out, row, field)
  }
  for (i in seq_len(nrow(rec))) {
    id <- rec$record_id[i]
    tag <- if (is.na(id)) sprintf("records row %d", i) else paste("records", id)
    if (is.na(id)) { add("records", NA, "", "record_id", paste0(tag, ": a record_id")); next }
    if (is.na(rec$dataset[i])) {
      add("records", NA, id, "dataset", paste0(tag, ": its dataset"))
    } else if (!rec$dataset[i] %in% x$datasets$dataset) {
      add("records", NA, id, "dataset", sprintf("%s: dataset %s is not one of the datasets",
                                               tag, rec$dataset[i]))
    }
    if (!is.na(rec$where[i]) &&
        inherits(tryCatch(str2lang(rec$where[i]), error = function(e) e), "error")) {
      add("records", NA, id, "where", sprintf("%s: the condition is not R: %s", tag, rec$where[i]))
    }
  }
  for (i in which(duplicated(rec$record_id) & !is.na(rec$record_id))) {
    add("records", NA, rec$record_id[i], "record_id",
        sprintf("records %s: named twice", rec$record_id[i]))
  }
  a <- x$analyses
  r <- a$records %||% rep(NA_character_, nrow(a))
  for (i in which(!is.na(r))) {
    tag <- paste(a$output_id[i], a$analysis_id[i], sep = " / ")
    if (!r[i] %in% rec$record_id) {
      add("analyses", a$output_id[i], a$analysis_id[i], "records", sprintf(
        "%s: records %s is not one of the records sheet's (%s)", tag, r[i],
        if (nrow(rec)) paste(stats::na.omit(rec$record_id), collapse = ", ") else "none"))
    }
    if (!is.na(a$dataset[i]) || !is.na(.data_col(a)[i])) {
      add("analyses", a$output_id[i], a$analysis_id[i], "records", sprintf(
        "%s: `records` says the dataset and the records; leave `dataset` and `data` blank", tag))
    }
  }
  do.call(rbind, pr)
}

# The "any" row's label of a set of records: its any_label, else
# "Any <id>"
.records_any_label <- function(rec, id) {
  k <- match(id, rec$record_id)
  if (is.na(k)) return(NULL)
  if (!is.na(rec$any_label[k])) rec$any_label[k] else paste("Any", id)
}

# ---- a table's analyses have its columns' `by` ---------------------------------

# In a table whose plan has its columns (table_plan(cols = TRT01A)), an
# analysis with no `by` is a mistake more often than not: its statistics
# would not split by the columns.  A problem each, saying the by to write.
# Not one: an analysis that counts the columns' variable itself (the
# groups' N), a `custom` one, one inside another (its parent's by), the
# study's N (total_n), one whose method takes no by (its arms in a model),
# and `by: []` -- no columns, said so ("(none)").
# And the other way: an analysis whose method takes no `by` and writes one
# (the program would hand it to the function, which stops: cards'
# "`...` must be empty", a model's "duplicate names") -- in any report.
# `tables`: the table sheets' `tables` (output_id, cols); `ards` the ards
# sheet: an item whose calls say their own `by` (a shift table's cells,
# Total row ...) is not one either.
.by_needed_problems <- function(a, tables, ards = NULL) {
  out <- .spec_problems_empty()
  if (is.null(a) || !nrow(a)) return(out)
  if (is.null(tables) || !nrow(tables) || is.null(tables$cols)) {
    tables <- data.frame(output_id = character(), cols = character(), stringsAsFactors = FALSE)
  }
  pr <- list(out)
  par <- a$parent %||% rep(NA_character_, nrow(a))
  for (i in seq_len(nrow(a))) {
    by <- if (!is.null(a$by)) trimws(a$by[i]) else NA_character_
    if (!is.na(by) && nzchar(by) && !identical(by, "(none)") && is.na(par[i]) &&
        !identical(a$method[i], "custom") && isFALSE(.method_takes_by(a$method[i]))) {
      pr[[length(pr) + 1L]] <- .spec_problem(sprintf(paste(
        "%s / %s: `by: [%s]`, but its method %s (%s()) takes no `by` -- its groups are",
        "the terms of its model or test (`args:`): write by: [] (the table's columns",
        "read the statistics by their own keys)"),
        a$output_id[i], a$analysis_id[i], paste(.split_bar(by), collapse = ", "),
        a$method[i], .method_call(a$method[i])),
        "analyses", a$output_id[i], a$analysis_id[i], "by")
      next
    }
    k <- match(a$output_id[i], tables$output_id)
    if (is.na(k) || is.na(tables$cols[k]) || !nzchar(trimws(tables$cols[k]))) next
    if (!is.na(a$by[i]) || !is.na(par[i]) || identical(a$method[i], "custom")) next
    # (a value or a model: not in the ARD, the table's columns do not read it)
    if (.item_type(a[i, ]) != "ard") next
    if (.item_calls_by(a, ards, i)) next
    cols <- .table_group_cols(tables$cols[k])
    if (!length(cols)) next
    v <- .split_bar(a$variables[i])
    if (length(v) && all(v %in% cols)) next
    # (the study's N: no by)
    if (grepl("total_n", a$method[i], fixed = TRUE)) next
    # a method that takes no by (its arms in a model: cardx's emmeans,
    # car_anova, stats_aov; cards' total_n)
    if (isFALSE(.method_takes_by(a$method[i]))) next
    pr[[length(pr) + 1L]] <- .spec_problem(sprintf(paste(
      "%s / %s: no `by`, in a table whose columns are %s (table_plan(cols = %s)): write",
      "by: [%s] -- or by: [] for an analysis that has no columns"),
      a$output_id[i], a$analysis_id[i], paste(cols, collapse = ", "),
      paste(cols, collapse = ", "), paste(cols, collapse = ", ")),
      "analyses", a$output_id[i], a$analysis_id[i], "by")
  }
  do.call(rbind, pr)
}

# The function a method calls, as text (`cardx::ard_car_anova`); the method
# itself when it is no key of tfl_ard_methods() (a function named)
.method_call <- function(m) {
  keys <- tfl_ard_methods()
  k <- .method_key(m, keys)
  if (is.na(k)) m else keys$call[k]
}

# Does method `m`'s function take a `by`?  TRUE when it has a `by` (`.by`)
# argument -- a generic (cards::ard_tabulate(data, ...)) by its data frame
# method's; FALSE when it has none, its `...` included (cardx's
# ard_car_anova(x, ...) hands `...` to its model, cards::ard_total_n()
# checks it empty); NA when the function is not known (not installed, R
# code).
.method_takes_by <- function(m) {
  # (a study helper: its groups are its model's, its `by` a name among its args)
  if (!is.null(.study_helper(.method_call(m)))) return(FALSE)
  f <- .method_fun(m)
  if (is.null(f)) return(NA)
  has <- function(f) any(c("by", ".by") %in% names(formals(f)))
  if (has(f)) return(TRUE)
  call <- .method_call(m)
  if (any(grepl("UseMethod", deparse(body(f)), fixed = TRUE)) && grepl("::", call, fixed = TRUE)) {
    pkg <- sub("::.*$", "", call)
    g <- tryCatch(utils::getS3method(sub("^.*::", "", call), "data.frame", optional = TRUE,
                                     envir = asNamespace(pkg)),
                  error = function(e) NULL)
    if (is.function(g)) return(has(g))
    return(NA)
  }
  FALSE
}

# Has item i calls (ards:) of its own that say a `by`?  Its rows' list
# column `ards`, or the ards sheet's rows of its output and id
.item_calls_by <- function(a, ards, i) {
  own <- if (!is.null(a$ards) && is.list(a$ards)) a$ards[[i]]
  if (length(own)) return(any(vapply(own, function(e) length(e$by) > 0L, NA)))
  if (!is.data.frame(ards) || !nrow(ards) || is.null(ards$by)) return(FALSE)
  hit <- ards$output_id %in% a$output_id[i] & ards$analysis_id %in% a$analysis_id[i]
  any(!is.na(ards$by[hit]) & nzchar(trimws(as.character(ards$by[hit]))))
}

# The groups sheet and the analyses that name its groups: a level names its
# group; an analysis names groups the sheet has, and takes group2 for them
# (not with strata, nor with a `by` of two variables, which take it too)
.ard_groups_problems <- function(x, a) {
  gd <- x$groups
  if (!is.data.frame(gd)) gd <- NULL
  out <- list(.spec_problems_empty())
  add <- function(i, msg) out[[length(out) + 1L]] <<- .ard_problem(a, i, "groups", msg)
  if (!is.null(gd) && nrow(gd) > 0L && anyNA(gd$group_id)) {
    out[[length(out) + 1L]] <- .spec_problem("`groups$group_id` is blank: each level names its group",
                                             "groups", NA_character_,
                                             as.character(which(is.na(gd$group_id))[1L]), "group_id")
  }
  known <- unique(stats::na.omit(if (is.null(gd)) character() else gd$group_id))
  for (i in seq_len(nrow(a))) {
    g <- .split_bar(a$groups[i] %||% NA)
    if (!length(g)) next
    bad <- setdiff(g, known)
    if (length(bad)) {
      add(i, sprintf("%s / %s: groups %s not in the `groups` sheet (data.yml `groups:`)%s",
                     a$output_id[i], a$analysis_id[i], paste(bad, collapse = ", "),
                     if (length(known)) paste0("; it has ", paste(known, collapse = ", ")) else ""))
    }
    if (!is.na(a$strata[i]) || length(.split_bar(a$by[i])) > 1L) {
      add(i, sprintf(paste("%s / %s: `groups` take group2 / group2_level, which `strata` or a",
                           "`by` of two variables take too: give one of them"),
                     a$output_id[i], a$analysis_id[i]))
    }
  }
  do.call(rbind, out)
}

# The code of study function files `files` (relative to `dir`) and of the
# files they `source()` in turn, as lines; NULL when one cannot be read (not
# there, a folder, a `source()` of anything but a text)
.source_files_code <- function(files, dir) {
  abs <- function(f) grepl("^([/~]|[A-Za-z]:)", f)
  seen <- character()
  out <- character()
  queue <- files
  while (length(queue)) {
    f <- queue[1L]
    queue <- queue[-1L]
    p <- if (abs(f)) f else file.path(dir, f)
    if (p %in% seen) next
    seen <- c(seen, p)
    if (!file.exists(p) || dir.exists(p)) return(NULL)
    code <- readLines(p, warn = FALSE)
    ex <- tryCatch(parse(text = code, keep.source = FALSE), error = function(e) NULL)
    if (is.null(ex)) return(NULL)
    out <- c(out, code)
    calls <- list()
    walk <- function(e) {
      if (is.call(e)) {
        if (identical(e[[1L]], as.name("source"))) calls[[length(calls) + 1L]] <<- e
        for (a in as.list(e)) if (!missing(a)) walk(a)
      }
    }
    for (e in ex) walk(e)
    for (cl in calls) {
      arg <- if (length(cl) > 1L) cl[[2L]]
      if (!is.character(arg) || length(arg) != 1L) return(NULL)
      queue <- c(queue, arg)
    }
  }
  out
}
