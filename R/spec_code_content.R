# ============================================================================
#  BIGN, and a report's content run or written as code
# ----------------------------------------------------------------------------
#  tfl_content_run(), tfl_content_code(), tfl_normalize_code(),
#  tfl_table_plan().  (Moved from R/spec_code.R.)
# ============================================================================

# ---- BIGN: the column headings' N, apart from the table ---------------------
# tflspec picks a report's rows by output_id and tells its analyses apart
# by analysis_id; BIGN's rows (the subjects of each group, the headings'
# N, canon 23a41ff) are not the table's.  The table is made from the other
# rows, and BIGN's numbers go to rtfreporter apart, as
# plan_col_header(values = list(n = )): rtfreporter reads neither
# output_id nor analysis_id (the user's rule, 2026-11-21; rtfreporter#1103,
# BIGN's rows among a shift table's made a page of their own).  Which rows
# are BIGN's, and their n, is the study helpers' rule (study_helpers.R:
# bign_values(), bign_drop()), written once for the programs and tflspec.
# BIGN's analysis_id, as tflspec's checks of a spec name it (the helpers,
# base R run without tflspec, name the same id)
.bign_id <- "BIGN"

# Does the BIGN rule apply to the report?  Every table made from an ARD
# (not a table of records): the program splits BIGN's rows off whatever
# the ARD holds, so the rule does not hang on how the spec was read (a
# spec file, a workbook, a planner's copy) -- tfl_bign_values() and
# tfl_bign_drop() find no BIGN row and change nothing
.bign_applies <- function(output) {
  identical(output$kind, "table") && !identical(output$data$source, "dataset")
}

# A header text's population token: {n}, {n1}, {n:Placebo}
.bign_token_re <- "[{]n[0-9]*(:[^}]*)?[}]"

# The content with `value` (list(n = ), or the program's `bign`) as the `n`
# of each plan_col_header() whose text says {n} and whose values give no
# `n` of their own: values with other tokens only (`list(N = "table")`)
# keep them and get BIGN's n beside them.  attr "used": whether one took it
.bign_header_items <- function(content, value) {
  used <- FALSE
  out <- lapply(content, function(it) {
    if (!.card_has_editor(.schema_fn_name(it$fn), "header_lines")) return(it)
    v <- it$args$values
    if (!is.null(v) && !(is.list(v) && !is.object(v) && length(v) &&
                         !is.null(names(v)) && all(nzchar(names(v))) && !"n" %in% names(v))) {
      return(it)
    }
    txt <- as.character(unlist(list(it$args$header, it$args$lines), use.names = FALSE))
    if (!any(grepl(.bign_token_re, txt))) return(it)
    it$args$values <- if (is.null(v)) value else c(v, list(n = .bign_n_of(value)))
    used <<- TRUE
    it
  })
  attr(out, "used") <- used
  out
}

# The heading's N of every column the table has (SR1319): a table with two or more column
# variables, whose heading cells say `{n}` over a variable's values, needs the N of the
# group each such cell stands for -- named as the column is, each part by its own variable's
# labels.  A column with none stops, naming it: rtfreporter would take the nearest outer
# group's N (the arm's under a sex's cell), a number that is not the column's.
# (a heading with no `{n}`, an N that is no named vector, and a table made by a program
# the heading's values of which are the program's: nothing to check)
.header_n_check <- function(p, id = NULL) {
  cols <- p$roles$cols
  data <- p$data
  if (length(cols) < 2L || !is.data.frame(data) || !all(cols %in% names(data))) return(invisible(p))
  n <- NULL
  cells <- list()
  labs <- list()
  for (l in p$layers) {
    if (identical(l$kind, "header")) {
      if (!is.null(l$fields$values$n)) n <- l$fields$values$n
      cells <- c(cells, l$fields$header$cells)
    } else if (identical(l$kind, "labels")) {
      for (v in names(l$fields$labels)) labs[[v]] <- l$fields$labels[[v]]
    }
  }
  depth <- unique(unlist(lapply(cells, function(ce) {
    if (is.character(ce$text) && is.character(ce$span) && any(grepl("{n}", ce$text, fixed = TRUE))) match(ce$span, cols)
  })))
  depth <- sort(depth[!is.na(depth)])
  if (!length(depth)) return(invisible(p))
  page <- if (is.function(n)) attr(n, "page", exact = TRUE)
  parts_of <- function(d) {
    d <- d[stats::complete.cases(d[cols]), cols, drop = FALSE]
    unique(lapply(seq_len(nrow(d)), function(i) vapply(cols, function(v) {
      x <- as.character(d[[v]][i])
      l <- labs[[v]]
      if (is.character(l) && !is.null(names(l)) && x %in% names(l)) unname(l[x]) else x
    }, "")))
  }
  check <- function(nn, d, where) {
    if (!is.numeric(nn) || is.null(names(nn))) return()
    for (pt in parts_of(d)) for (j in depth) {
      key <- paste(pt[seq_len(j)], collapse = "____")
      if (!key %in% names(nn)) {
        .ard_stop(sprintf(paste0("%sthe column heading has no N for the column %s (%s): its cell ",
                                 "is named %s, and the heading's N are named %s.  A number of the ",
                                 "outer group would stand in its place."),
                          if (length(id)) paste0("Report ", id, ": ") else "", paste(pt[seq_len(j)], collapse = " / "),
                          where, key, paste(utils::head(names(nn), 12L), collapse = ", ")))
      }
    }
  }
  if (is.function(n)) {
    if (is.null(page) || !page %in% names(data)) return(invisible(p))
    for (v in unique(as.character(data[[page]][!is.na(data[[page]])]))) {
      d <- data[as.character(data[[page]]) %in% v, , drop = FALSE]
      nn <- n(d)
      if (is.null(nn)) .ard_stop(sprintf("%sthe column heading has no N for the page %s = %s",
                                          if (length(id)) paste0("Report ", id, ": ") else "", page, v))
      check(nn, d, paste0(page, " ", v))
    }
  } else check(n, data, "the table")
  invisible(p)
}

# the `n` of BIGN's values: the program's `bign$n`, a list's own `n`
.bign_n_of <- function(value) {
  if (inherits(value, "tfl_r")) return(tfl_r(paste0(unclass(value), "$n")))
  if (is.list(value) && !is.object(value)) return(value$n)
  value
}

# BIGN's variable: the table's column variable (the first of
# table_plan(cols = ), as the content says it), whose values name the
# columns the header's N goes under; NULL when the content has none
.bign_var <- function(content) {
  v <- .bign_vars(content)
  if (length(v)) v[[1L]]
}

# all of the table's column variables (table_plan(cols = ), as the content
# says them), in order; character(0) when there is none
.bign_vars <- function(content) {
  for (it in content) {
    if (!.card_has_editor(.schema_fn_name(it$fn), "roles")) next
    v <- as.character(unlist(it$args$cols, use.names = FALSE))
    v <- trimws(unlist(strsplit(v, "|", fixed = TRUE)))
    v <- v[nzchar(v)]
    if (length(v)) return(v)
  }
  character()
}

# The labels the content gives the values of `var` (its plan_labels()
# entry: the code lists' labels .tpl_labels_items() added, or the
# report's own): the column keys the header's N goes under are these,
# so BIGN's n is named by them too.  A character vector code = label, or
# the entry's R (tfl_r) as it is; NULL when there is none
.bign_labels <- function(content, var) {
  var <- var[!is.na(var)]
  if (!length(var)) return(NULL)
  one <- function(var) {
    for (it in content) {
      if (!.card_has_role(.schema_fn_name(it$fn), "labels")) next
      v <- it$args[[var]]
      if (inherits(v, "tfl_r")) return(v)
      v <- unlist(v)
      if (is.character(v) && !is.null(names(v))) {
        v <- v[nzchar(names(v)) & names(v) != var]
        if (length(v)) return(v)
      }
    }
    NULL
  }
  # (one column variable: its labels as they are.  Several: the labels of
  # EACH, in a list named by the variable, so that each part of a cell's name
  # is relabelled by its own variable's labels -- the column keys the header's
  # N goes under are these)
  if (length(var) == 1L) return(one(var))
  out <- lapply(stats::setNames(var, var), one)
  out <- out[!vapply(out, is.null, NA)]
  if (length(out)) out
}

# The page variable of a table made a page for each value of a subject
# variable (page_by): the table_plan() row key that plan_paginate_rows(
# page_by = ) names, as the variable it holds; NULL for none
.bign_page <- function(content, output = NULL) {
  key <- NULL
  for (it in content) {
    # (the card that gives `page_by` is the one: its key says it)
    if (is.character(it$args$page_by) && length(it$args$page_by) == 1L) key <- it$args$page_by
  }
  if (is.null(key)) return(NULL)
  for (it in content) {
    if (!.card_has_editor(.schema_fn_name(it$fn), "roles")) next
    r <- it$args$rows
    if (!is.null(r) && !is.null(names(r)) && key %in% names(r)) {
      return(.bign_page_if_by(as.character(unlist(r[[key]])), output))
    }
  }
  NULL
}

# The page variable only when the ARD's definition makes BIGN by it (the
# BIGN item's `by` holds it): each page then has its own N.  A BIGN item
# that counts the groups alone (a page for each parameter) gives every page
# the same N, so no `page`; an output with no BIGN item keeps what the
# content says.
.bign_page_if_by <- function(page, output) {
  items <- c(output$ard$analyses, output$analysis$analyses)
  big <- Filter(function(a) identical(as.character(a$id), .bign_id), items)
  if (!length(big)) return(page)
  by <- as.character(unlist(lapply(big, function(a) a$by)))
  if (any(page %in% by)) page else NULL
}

# The Total column's heading when the content makes one: its plan_total()
# items' label and direction, the last given of each (as the layers
# merge them), the label "Total" when none gives it.  NULL when there is
# no plan_total(), when it totals rows only, or when its label is not one
# text.  Its N is the groups' sum (tfl_bign_values(total = )).
.bign_total <- function(content) {
  hit <- FALSE
  label <- NULL
  dir <- NULL
  val <- function(x) if (inherits(x, "tfl_unset")) NULL else unlist(x)
  for (it in content) {
    if (!.card_has_role(.schema_fn_name(it$fn), "total")) next
    hit <- TRUE
    if ("label" %in% names(it$args)) label <- val(it$args$label)
    if ("direction" %in% names(it$args)) dir <- val(it$args$direction)
  }
  if (!hit || identical(as.character(dir), "rows")) return(NULL)
  if (is.null(label)) return("Total")
  if (is.character(label) && length(label) == 1L && !is.na(label) && nzchar(label)) label else NULL
}

# The same, as the program's lines on its ARD object `obj`: `bign`, the
# header's values, when a heading reads it (with a Total and no such
# heading, the call alone, for its stop), then the ARD without BIGN's
# rows -- the study's helpers (study_helpers.R: bign_values(),
# bign_drop()), so the program runs without tflspec (A10, 2026-11-24)
.bign_code <- function(obj, n = TRUE, labels = NULL, total = NULL, page = NULL) {
  txt <- function(x) if (inherits(x, "tfl_r")) as.character(x)
                     else paste(deparse(x, width.cutoff = 500L), collapse = "")
  lab <- if (is.list(labels) && !is.object(labels)) {
    paste0("list(", paste(sprintf("%s = %s", vapply(names(labels), function(v) if (make.names(v) == v) v else q(v), ""),
                                  vapply(labels, txt, "")), collapse = ", "), ")")
  } else if (!is.null(labels)) txt(labels)
  c("# BIGN: the column headings' N, apart from the table's rows",
    if (n) sprintf("bign <- bign_values(%s%s%s%s)", obj,
                   if (is.null(lab)) "" else paste0(", labels = ", lab),
                   if (is.null(total)) "" else paste0(", total = ", q(total)),
                   if (is.null(page)) "" else paste0(", page = ", q(page))),
    # (a header that shows no N: BIGN is still read, for bign_values() stops
    # a Total that would count a subject twice)
    if (!n && !is.null(total)) c("# (a Total: stops when it would count a subject more than once)",
                                 sprintf("invisible(bign_values(%s, total = %s))", obj, q(total))),
    sprintf("%s <- bign_drop(%s)", obj, obj),
    "")
}

#' BIGN: the column headings' N, apart from the table's rows
#'
#' A report's ARD holds the subjects of each group as the rows of its
#' `BIGN` analysis (`analysis_id == "BIGN"`): they are the column
#' headings' N, not the table's cells.  tflspec takes them out before the
#' table is made and gives their numbers to rtfreporter apart, as
#' `plan_col_header(values = )`; rtfreporter reads no `analysis_id`.
#' [tfl_content_run()] calls these two.  They are the study helpers
#' `bign_values()` and `bign_drop()` ([tfl_helpers_code()]): the program of
#' a table made from an ARD calls those, so it runs without tflspec, and
#' the rule is written once.
#'
#' @param ard An ARD (a data frame with `analysis_id`, `stat_name` and
#'   `stat`).  Without those columns, or with no BIGN row, nothing is
#'   found and nothing changes.
#' @param labels The labels the table's column variable takes (a named
#'   character vector, code = label, as its `plan_labels()` entry): the
#'   numbers are named as the columns are.  With several column variables, a
#'   list of such vectors named by the variable.  `NULL`: the codes.
#' @param total The Total column's heading, when the table has one
#'   (`plan_total()`'s label, "Total" when it gives none): its N is the
#'   groups' sum, under that name (a subject in several groups is counted
#'   once when BIGN has the statistic `N_once`).  `NULL` (default): no Total
#'   column.
#' @param page The name of the variable the table's pages are of (a table
#'   with a page for each value of a subject variable), when BIGN counts by
#'   it too.  The numbers are then each page's own: `n` is a function of
#'   the page's data.  `NULL` (default): one table.
#' @return `tfl_bign_values()`: `list(n = )`, the n of each group named by
#'   its value (one unnamed number when BIGN has no group), for
#'   `plan_col_header(values = )`; `NULL` when the ARD has no BIGN row.  With
#'   several column variables the names can join their values with `____`.  A
#'   group with two different n is an error.
#'   `tfl_bign_drop()`: the ARD without its BIGN rows (kept as its attribute
#'   `tfl_bign`, where `tfl_bign_values()` finds them), nor the rows of the
#'   subjects with a record (`ANY_RECORD`, kept as its attribute
#'   `tfl_any_record`), which no table prints.
#' @examples
#' ard <- data.frame(analysis_id = c("BIGN", "BIGN", "SEX"),
#'                   variable_level = I(list("Drug X", "Control", "F")),
#'                   stat_name = c("n", "n", "n"), stat = I(list(80, 78, 41)))
#' tfl_bign_values(ard, labels = c("Drug X" = "Drug X 200 mg"))
#' tfl_bign_values(ard, total = "Total")
#' nrow(tfl_bign_drop(ard))
#' @export
tfl_bign_values <- function(ard, labels = NULL, total = NULL, page = NULL) {
  .helpers_env()$bign_values(ard, labels = labels, total = total, page = page)
}

#' @rdname tfl_bign_values
#' @export
tfl_bign_drop <- function(ard) .helpers_env()$bign_drop(ard)


#' Make a report's content, from its spec file, without its code
#'
#' Runs what [tfl_content_code()] writes: the same items, in the same order,
#' each applied with `do.call()` -- for a table, the data's steps
#' (`normalize_ard()`), `table_plan()` and its layers.  The two read one
#' list of calls, so running the written code gives the same object; it is
#' the quick way for a preview, the app or an assistant's check.  A report
#' whose content is its own code (`content: !r`) runs it, after the
#' data's steps, and gives what it leaves in `content`: a ggplot, an
#' rtfplot, a `table_plan`, a data frame or rtftable pages, or a list of
#' them, for any kind of report, as its program's `report_content()`
#' checks; anything else stops with an error of class
#' `tfl_content_contract` that names the report and what it gave.
#'
#' A table's or listing's content that makes named objects (object cards,
#' `- {name, from, calls}`) makes each in order, as its program writes
#' them: an object the page places with the table's own rules, the others
#' as their statements.  With `page: layout:` it gives every object by name
#' (the layout's are checked: each made, each a table) -- what
#' [tfl_report()] takes; with none, the last object, the plan.  So does a
#' report's own code that leaves a named list, with a layout (see
#' [tfl_read_output()], "Several objects in one report").
#'
#' @param output A report ([tfl_output()]), resolved: one whose template is
#'   not applied yet ([tfl_resolve_output()]) is an error.
#' @param data The data the content starts from: the ARD (or the normalized
#'   ARD when the content has no `normalize_ard()` item).  For a table with
#'   `data.steps`, the object the output names
#'   (`data.object`, `ard` by default): `data` is that object after the
#'   content's `normalize_ard()` (as it is when the content has none), and
#'   the steps start from `data`.  For a figure, a
#'   named list of the objects its code reads: the datasets by their names
#'   in lower case (`adtte`), and `ard`.  For a report whose content is
#'   its own code, a named list of the objects it reads, by name: the
#'   report's analysis data (`ard.analysis_data`, by id), the study's
#'   datasets it names (`adsl`), and `ard` when the report has analyses
#'   ([tfl_run_output()] gives them so).  A sample dataset of tflspec's it
#'   names and is not given stops (class `tfl_content_data`): never the
#'   sample data.
#' @param study For content objects whose `from:` names a study dataset
#'   (`from: adae`): the study, whose `spec/data.yml` says where it is (read
#'   from the working directory, the study folder).  For a figure with an analysis set (its data's
#'   `population:`) that reads a dataset: the study ([tfl_read_study_spec()])
#'   or its folder.  The set's subjects are made as the report's program
#'   makes them (its data part, from the study's files) and every dataset
#'   the figure reads is joined to them.  Such a figure given no study, or
#'   a set the study does not define, is an error: never a figure of every
#'   subject.
#' @return For a table or a listing, the [rtfreporter::table_plan()]; for a
#'   figure, the ggplot; for a report whose content is its own code, what the
#'   code leaves in `content`; for a report that places several objects
#'   (`page: layout:`), the objects its content makes, a named list.  The
#'   items of another kind of report are not run: an error.
#' @examples
#' if (requireNamespace("cards", quietly = TRUE)) {
#'   ard <- cards::ard_stack(cards::ADSL, .by = ARM,
#'                           cards::ard_tabulate(variables = SEX))
#'   out <- tfl_output("T-1", "table", template = NULL, content = list(
#'     tfl_item("normalize_ard", list()),
#'     tfl_item("table_plan", list(cols = "ARM", rows = list(group = "variable"))),
#'     tfl_item("plan_cells", list(categorical = "{n} ({p:.1f%})"))))
#'   p <- tfl_content_run(out, ard)
#'   class(p)
#' }
#' @seealso [tfl_content_code()]
#' @export
tfl_content_run <- function(output, data, study = NULL) {
  if (!inherits(output, "tfl_output")) {
    .ard_stop("tfl_content_run(): `output` is a report, tfl_output().")
  }
  # (a template not applied yet: its cards are not the report's, and a figure
  # would draw nothing)
  tpl <- if (!isTRUE(attr(output, "resolved"))) .tpl_spec_of(output)
  if (!is.null(tpl)) {
    .ard_stop(sprintf(paste0("tfl_content_run(): the template of %s (%s) is not applied yet; give the report ",
                             "resolved, tfl_resolve_output(output, study)."),
                      output$id, paste(tpl$name, collapse = ", ")))
  }
  # the study's rounding (sas when it says none), as its programs' setup sets
  # it, for the run
  if (is.list(study)) {
    old_r <- .study_rounding_option(study)
    on.exit(options(old_r), add = TRUE)
  }
  # (its template's series' own functions in scope, as tfl_content_code()
  # has them: tflspec#1096)
  # (and defined, for a table's plan that calls one: .spec_fun())
  # (where the packages its program attaches are found, as in a program: #1057)
  senv <- .fig_series_fns_eval(output, study, new.env(parent = .own_code_parent(dir = .series_study_dir(study))))
  old <- .ctx_set(list(series_env = if (length(ls(senv))) senv))
  on.exit(.ctx_set(old), add = TRUE)
  .with_series_fns(output, .content_run(output, data, study),
                   study_dir = .series_study_dir(study))
}

.content_run <- function(output, data, study = NULL) {
  if (inherits(output$content, "tfl_r")) return(.content_own_run(output, data, .series_study_dir(study)))
  if (identical(output$kind, "figure")) return(.content_fig_run(output, data, study))
  if (!output$kind %in% .kind_tabular()) {
    .ard_stop(sprintf(paste0("tfl_content_run(): a %s's content is not run ",
                             "yet; tables, listings and figures, for now."), output$kind))
  }
  # the content that holds objects (`name:`, `from:`, `calls:`): each made in
  # order, as the program writes them; a layout's objects by name (all that
  # the content made), else the last one, the plan
  if (.content_has_objects(output$content)) {
    objs <- .content_objects_run(output, data, study = study)
    if (.has_layout(output)) return(.layout_objects_check(output, objs))
    return(objs[[length(objs)]])
  }
  for (it in output$content) .schema_need_version(it)
  output$content[] <- lapply(output$content, .page_heading_item)
  # (a listing's labels as the program has them: `\n` is a line break)
  if (identical(output$kind, "listing")) output$content <- .content_listing_labels(output$content)
  # the study's code lists the content names (`!r study$codelists$SEX`): their
  # values, as the program's setup has them
  output$content <- .study_refs_eval(output$content, attr(output, "study_codelists"))
  # the code lists' labels: the ARD holds the codes, so the plan has them
  if (identical(output$kind, "table")) {
    output$content <- .tpl_labels_items(output$content, output$codelists)
    output$content <- .param_text_content(output, run = .param_text_run(output, study))
  }
  # plan_levels() the ARD already says: left out, as the program does
  if (identical(output$kind, "table")) output$content <- .levels_prune(output$content, output)
  # BIGN's rows: the headings' N, not the table's (.bign_applies())
  if (.bign_applies(output)) {
    if (.output_own_groups(output)) {
      so <- .sort_once(output$content, .bign_total(output$content))
      output$content[] <- so$content
      if (so$check) .helpers_env()$stop_sorted_twice(data)
    }
    v <- tfl_bign_values(data, labels = .bign_labels(output$content, .bign_vars(output$content)),
                         total = .bign_total(output$content), page = .bign_page(output$content, output))
    data <- tfl_bign_drop(data)
    if (!is.null(v)) output$content <- .bign_header_items(output$content, v)
  }
  # a table of records (its data a dataset: a table_plan(value = ) with
  # its parts) has no ARD to normalize
  if (identical(output$data$source, "dataset")) output$content <- .content_drop_data_steps(output$content)
  steps <- .content_r_steps(output)
  # (records made by .listing_data_of() have the steps done)
  if (isTRUE(attr(data, "tfl_steps_done"))) steps <- character()
  if (.content_rework(output)) {
    # a Rework runs as the program runs it: `data` is the output's object
    # normalized (the content's normalize_ard(), else as it is), the steps
    # leave the data the plan is made from
    .content_rework_need_data(steps, "tfl_content_run()")
    sp <- .content_rework_split(output$content)
    env <- new.env(parent = globalenv())
    obj <- output$data$object %||% "ard"
    assign(obj, data, envir = env)
    x <- data
    for (cl in .content_calls(sp$pre)) {
      x <- .spec_apply(.spec_fun(cl$fun), cl$args, first = x)
    }
    assign("data", x, envir = env)
    eval(parse(text = steps), env)
    return(.content_table_run(sp$rest, get("data", envir = env, inherits = FALSE),
                              kind = output$kind, id = output$id))
  }
  if (.own_code_leaves_ard(output, steps)) {
    env <- new.env(parent = globalenv())
    if (is.data.frame(data)) assign(output$data$object %||% "ard", data, envir = env) else list2env(as.list(data), envir = env)
    eval(parse(text = steps), env)
    if (!exists("ard", envir = env, inherits = FALSE)) {
      .ard_stop("tfl_content_run(): the report's own data code leaves neither `ard` nor `data`.")
    }
    return(.content_table_run(output$content, get("ard", envir = env, inherits = FALSE),
                              kind = output$kind, id = output$id))
  }
  if (length(steps)) {
    # the steps run as the program runs them: the output's object bound
    # to `data`, and what they leave in `data` is the plan's data
    env <- new.env(parent = globalenv())
    assign(output$data$object %||% "ard", data, envir = env)
    eval(parse(text = steps), env)
    if (!exists("data", envir = env, inherits = FALSE)) {
      .ard_stop("tfl_content_run(): the data.steps leave no `data`, the data the plan is made from.")
    }
    data <- get("data", envir = env, inherits = FALSE)
    return(.content_table_run(.content_drop_data_steps(output$content), data,
                              kind = output$kind, id = output$id))
  }
  .content_table_run(output$content, data, kind = output$kind, id = output$id)
}

.content_table_run <- function(content, data, kind = "table", id = NULL) {
  pl <- .content_table_pipeline(content, kind)
  # a table with parts: `data` the objects it reads, by name -- the table's
  # own (`data`, or the ARD `ard`) and each part's
  penv <- emptyenv()
  if (any(vapply(content, .is_part, NA))) {
    penv <- .content_parts_env(content, data)
    if (is.list(data) && !is.data.frame(data)) {
      own <- intersect(c("data", "ard"), names(data))
      data <- data[[own[1L]]]
    }
  }
  x <- data
  run <- function(cl, first) {
    .spec_apply(.spec_fun(cl$fun), cl$args, first = first, env = penv,
                call_env = .spec_ard_env(cl, data))
  }
  for (cl in pl$pre) x <- run(cl, x)
  p <- run(pl$head, x)
  for (cl in pl$steps) p <- run(cl, p)
  # cells only place statistics (canon 11-10): one the ARD lacks stops
  .cells_vs_ard(p, id)
  # the heading's N of every column: one that is missing stops (SR1319)
  .header_n_check(p, id)
  p
}

#' The code of a report's content, from its spec file
#'
#' Writes the program a report's `content:` stands for -- for a table, the
#' `table_plan()` pipeline: one line an item, in the items' order, with
#' their arguments as R takes them (`!r` as code, `{fn:, args:}` as the call
#' it names, maps and sequences as the vectors and lists each argument
#' takes; [tfl_schema()]).  An item the report does not write itself (one of
#' the study's defaults, a style or a template) says so in a comment above
#' it.  The
#' output is the report folded on its template's chain
#' (`tfl_resolve_output()`), so no `!unset` is left.
#'
#' A table's `plan_levels()` that says what its ARD already says is left
#' out, here and in [tfl_content_run()]: a column's order that is the
#' report's code list (applied when the ARD is made, a factor cards keeps
#' in its order), and the variables in the order of the ARD's analyses.
#' An order of the report's own, a column no analysis reads, a column an
#' analysis that is not cards' reads (cardx's survfit names the arms from
#' the strata) and a report whose data steps make its data keep theirs.
#'
#' A report whose content is its own code (`content: !r`, any kind: the
#' code leaves `content`) is that code, after the data's steps.  A figure's
#' content is its layers (the code of the design the report stands for:
#' its `data` steps and statistics, the layers, its code lists): the figure
#' in `content`, not saved.
#'
#' @param output A report ([tfl_output()]), resolved.
#' @param data The name of the object the pipe starts from; `NULL`: the
#'   output's `data$object`, else `ard` when the content normalizes it
#'   (a `normalize_ard()` item), else `data`.  A table with `data.steps`
#'   (optional R after `normalize_ard()` and before `table_plan()`) starts with `data <- ard |> normalize_ard(...)`
#'   (the content's own item with its arguments; `data <- ard` when it has
#'   none; `ard` is the output's object), then the steps as they are written,
#'   which start from `data` and leave `data`, and the pipe starts from
#'   `data`.  Steps that never name `data` are an error.  A table of records
#'   (`source: dataset`) and the report's own data code (`source: code`)
#'   have their steps alone, as they are written.
#' @param plan The name the plan is assigned to.
#' @param pipe `"|>"`, `"%>%"` or `"rstudio"` (RStudio's Insert Pipe
#'   Operator); `NULL` follows `getOption("rtfreporter.ard_pipe")`, else
#'   `"|>"`.
#' @param template `"call"` (default) or `"items"`.  A figure
#'   of a series template (`<series>/<template>`, resolved by
#'   [tfl_template_resolve()]) whose content is a content function's card
#'   (`km_curves`, `forest_hr`, `rate_plot`) is written, with `"call"`, as
#'   the call of that function, such as `content <- km_curves(km_fit = km_fit,
#'   ard = ard, params = list(...))` (the study's `fig_setup.R` defines it,
#'   so the program runs without tflspec), with the report's resolved
#'   arguments, one a line (`km_curves()`'s model `km_fit` written before
#'   it).  `"items"` writes the figure from its items instead.
#' @param study The study ([tfl_read_study_spec()]) or its folder; for a listing
#'   of records (`data: {source: dataset}`) the code starts with its data
#'   part, as [tfl_listing_code()] `part = "data"` writes it (the dataset
#'   read, its condition, code lists and order).  `NULL`: the content only.
#'   A figure with an analysis set (its data's `population:`) that reads a
#'   dataset starts with the set's subjects, made as the report's program
#'   makes them, and every dataset it reads is joined to them; with no
#'   study (or a set the study does not define) it starts with a `stop()`
#'   line saying so: never a figure of every subject.
#' @return The code, one element a line.
#' @examples
#' out <- tfl_output("T-1", "table", template = NULL, content = list(
#'   tfl_item("table_plan", list(cols = "TRTA", rows = list(group = "variable"))),
#'   tfl_item("plan_cells", list(categorical = "{n} ({p:.1f%})")),
#'   tfl_item("plan_sort", list(keys = c("-n")), from = "defaults")))
#' cat(tfl_content_code(out), sep = "\n")
#' @seealso [tfl_table_code()] for a table workbook; [tfl_schema()].
#' @export
tfl_content_code <- function(output, data = NULL, plan = "plan", pipe = NULL,
                             template = c("call", "items"), study = NULL) {
  if (!inherits(output, "tfl_output")) {
    .ard_stop("tfl_content_code(): `output` is a report, tfl_output().")
  }
  # (its template's series' functions for its cards, tflspec#1096)
  .with_series_fns(output, .content_code(output, data = data, plan = plan, pipe = pipe,
                                         template = match.arg(template), study = study),
                   study_dir = .series_study_dir(study))
}

# A BY page's heading names its page columns, `{TRT01A}`, one column or
# several.  rtfreporter takes a single column's value as `{value}` only: so
# it is written.
.page_heading_item <- function(it) {
  # (a list when the report file wrote `page_by: [TRT01A]`)
  by <- unlist(it$args$page_by)
  h <- it$args$heading
  if (!.card_has_role(.schema_fn_name(it$fn %||% ""), "row_pages") ||
      !is.character(by) || length(by) != 1L || !is.character(h) || length(h) != 1L) {
    return(it)
  }
  it$args$heading <- gsub(paste0("{", by, "}"), "{value}", h, fixed = TRUE)
  it
}

# What tfl_content_code() writes.  `piped`: the plan starts from `data` as
# its input (`plan <- data |> table_plan(...)`: a content object's `from:`),
# not as table_plan()'s first argument.
.content_code <- function(output, data = NULL, plan = "plan", pipe = NULL,
                          template = c("call", "items"), study = NULL, piped = FALSE) {
  # the content as the report's own code (`content: !r`, the old
  # content_code): written as it is, after the data's steps; it leaves
  # `content`
  if (inherits(output$content, "tfl_r")) {
    steps <- .content_steps_code(.content_r_steps(output))
    own <- unlist(strsplit(as.character(output$content), "\n", fixed = TRUE))
    return(c(steps, if (length(steps)) "", own))
  }
  # a format set's digits (plan_digits(continuous = continuous_1)): the
  # program's digset_<name>, written above the content (R/format_sets.R)
  output$content <- .digsets_for_program(output$content)
  ds <- attr(output$content, "digsets")
  attr(output$content, "digsets") <- NULL
  if (length(ds)) {
    return(c(.digset_lines(ds, attr(output, "study_format_sets")),
             .content_code(output, data = data, plan = plan, pipe = pipe, template = template,
                           study = study, piped = piped)))
  }
  # a figure: its layers, as the figure designer writes them
  if (identical(output$kind, "figure")) {
    # (a content function's card, `- km_curves: {...}`: the function's call)
    series <- .content_fig_series_code(output)
    if (!is.null(series) && identical(match.arg(template), "call")) return(series)
    # the report's subjects (its analysis set), made as its program's data
    # part makes them, its reads joined to them; a set they cannot be made
    # for: its stop() line (as the program's), no subjects (canon 11-15)
    sj <- tryCatch(.fig_session_subjects(output, study, "tfl_content_code()"),
                   tfl_fig_subjects = function(e) list(
                     code = sprintf("stop(%s)", q(conditionMessage(e))),
                     subjects = NULL))
    attr(output, "fig_subjects") <- sj$subjects
    return(.fig_code_with_subjects(.content_fig_code(output, .series_study_dir(study)), sj))
  }
  if (!output$kind %in% .kind_tabular()) {
    .ard_stop(sprintf(paste0("tfl_content_code(): a %s's content is not written ",
                             "yet; tables, listings and figures, for now."), output$kind))
  }
  # the content that holds objects (`name:`, `from:`, `calls:`): each its own
  # statement, the last one the plan
  if (.content_has_objects(output$content)) {
    return(.content_objects_code(output, data, plan, pipe, template, study))
  }
  for (it in output$content) .schema_need_version(it)
  output$content[] <- lapply(output$content, .page_heading_item)
  if (identical(output$kind, "listing")) output$content <- .content_listing_labels(output$content)
  # the study's rounding is the setup's option, not a report's item
  if (!is.null(attr(output, "study_rounding"))) {
    output$content <- .items_for_program(output$content, attr(output, "study_rounding"))
  }
  # the code lists' labels: the ARD holds the codes, so the plan has them
  if (identical(output$kind, "table")) {
    output$content <- .tpl_labels_items(output$content, output$codelists)
    output$content <- .param_text_content(output)
  }
  # plan_levels() the ARD already says (a code list applied when the ARD is
  # made, the variables in its order): not written (R/spec_levels.R)
  if (identical(output$kind, "table")) output$content <- .levels_prune(output$content, output)
  # a table of records (its data a dataset: a table_plan(value = ) with
  # its parts) has no ARD to normalize
  if (identical(output$data$source, "dataset")) output$content <- .content_drop_data_steps(output$content)
  # BIGN's rows: the headings' N, not the table's (.bign_applies()); the
  # lines that take them out go just before the table, on the object it
  # reads (after the data's steps: normalize_ard() keeps BIGN's rows), as
  # tfl_table_code() writes them, so a program's data part never has them
  bign <- .bign_applies(output)
  sorted <- FALSE
  if (bign) {
    if (.output_own_groups(output)) {
      so <- .sort_once(output$content, .bign_total(output$content))
      output$content[] <- so$content
      sorted <- so$check
    }
    output$content <- .bign_header_items(output$content, tfl_r("bign"))
    bign_n <- isTRUE(attr(output$content, "used"))
    attr(output$content, "used") <- NULL
    # (a Total of the groups: an analysis counts it, `overall`)
    overall <- any(vapply(output$ard$analyses, function(a) isTRUE(.ard_yes(a$overall %||% NA)), NA))
  }
  bign_pre <- function(obj) if (bign) c(if (sorted) sprintf("stop_sorted_twice(%s)", obj), .bign_code(obj, n = bign_n,
                                                   labels = .bign_labels(output$content, .bign_vars(output$content)),
                                                   total = if (bign_n || overall) .bign_total(output$content),
                                                   page = .bign_page(output$content, output)))
  # the object the pipe starts from: the output's own name for it, else
  # the ARD when the content normalizes it, else the normalized data
  # the data's steps (`data.steps`, the Rework, the old process_code): R
  # on `data`, between the normalization and the plan, as
  # .content_steps_code() writes it
  steps <- .content_r_steps(output)
  if (.content_rework(output)) {
    # `data <- ard |> normalize_ard(...)` (the content's, else `data <- ard`),
    # the Rework, the plan from `data`
    .content_rework_need_data(steps, "tfl_content_code()")
    sp <- .content_rework_split(output$content)
    return(c(.drop_attached_ns(
               .content_rework_normalize_code(sp$pre, output$data$object %||% "ard", pipe)),
             .content_steps_code(steps), "", bign_pre(data %||% "data"),
             .content_table_code(sp$rest, data = data %||% "data",
                                 plan = plan, pipe = pipe, kind = output$kind, piped = piped)))
  }
  if (.own_code_leaves_ard(output, steps)) {
    # (the ARD the report's own code leaves: normalized in the plan, as any ARD)
    return(c(strsplit(.code_piece(paste(steps, collapse = "\n"), "ard", "name"), "\n", fixed = TRUE)[[1L]],
             "", bign_pre("ard"),
             .content_table_code(output$content, data = "ard", plan = plan, pipe = pipe,
                                 kind = output$kind, piped = piped)))
  }
  if (length(steps)) {
    # a listing of a study's records: its data part makes them, the steps
    # in it (the rework: .records_rework()), where the steps stand alone
    # for a program that has made `data`
    if (!is.null(study) && identical(output$kind, "listing") &&
        identical(output$data$source, "dataset")) {
      return(c(.content_listing_data(output, study), "",
               .content_table_code(.content_drop_data_steps(output$content),
                                   data = data %||% "data", plan = plan, pipe = pipe,
                                   kind = output$kind, piped = piped)))
    }
    # the steps make the data: no normalize_ard() of the defaults after them
    return(c(.content_steps_code(steps), "", bign_pre(data %||% "data"),
             .content_table_code(.content_drop_data_steps(output$content),
                                            data = data %||% "data",
                                            plan = plan, pipe = pipe, kind = output$kind,
                                            piped = piped)))
  }
  if (is.null(data)) {
    pre <- any(vapply(output$content, function(it)
      .schema_fn_name(it$fn) %in% .content_data_steps, NA))
    data <- output$data$object %||% if (pre) "ard" else "data"
  }
  # a listing of records: its data part first, the sheets' writer's
  recs <- if (!is.null(study) && identical(output$kind, "listing") &&
              identical(output$data$source, "dataset")) .content_listing_data(output, study)
  c(recs, if (length(recs)) "", bign_pre(data),
    .content_table_code(output$content, data = data, plan = plan, pipe = pipe,
                        kind = output$kind, piped = piped))
}

# A listing's data part for its content code: tfl_listing_code(part =
# "data"), the one writer both paths share (R/spec_parts.R)
.content_listing_data <- function(output, study) {
  if (is.character(study) && length(study) == 1L) study <- tfl_read_study_spec(study)
  s <- .ard_spec_of_output(output, study)
  .records_code(output, output$data, "data", s$spec, s$codelists)
}

# A listing's labels as the sheets write them (.listing_label(): a
# backslash-n is a line break), the one place for both paths
.content_listing_labels <- function(content) {
  fix <- function(a) {
    for (nm in intersect(c("label", "sep"), names(a))) {
      if (is.character(a[[nm]])) a[[nm]] <- .listing_label(a[[nm]])
    }
    a
  }
  lapply(content, function(it) {
    if (!.card_is_head(.schema_fn_name(it$fn), "listing")) return(it)
    it$args$cols <- lapply(it$args$cols, function(cl) {
      if (is.list(cl) && is.list(cl$args)) cl$args <- fix(cl$args)
      cl
    })
    it
  })
}

# The data's steps (a Rework, the report's own data code) as the program
# writes them, one element a line: one expression as it is, else in a
# scope of its own that leaves `data` (.code_piece()), so what else they
# assign stays there
.content_steps_code <- function(steps) {
  if (!length(steps)) return(character())
  unlist(strsplit(.code_piece(paste(steps, collapse = "\n"), "data", "name"), "\n",
                  fixed = TRUE))
}

# A table's or a listing's data steps as code, one element a line: each
# `!r` step of `data.steps` as it is written.  A step that is not R (a
# figure's step map) is not a table's.
.content_r_steps <- function(output) {
  # the data step as the report's own code (`data: {source: code, code:
  # !r}`, the old data_code): that code is the step, whatever else data says
  if (identical(output$data$source, "code") && !is.null(output$data$code)) {
    return(unlist(strsplit(as.character(output$data$code), "\n", fixed = TRUE)))
  }
  st <- output$data$steps
  if (is.null(st) || !length(st)) return(character())
  if (inherits(st, "tfl_r") || is.character(st)) st <- as.list(st)
  bad <- !vapply(st, function(x) is.character(x) && length(x) == 1L, NA)
  if (any(bad)) {
    .ard_stop(sprintf(paste0("A %s's data.steps are R (`!r`); step %s is not."),
                      output$kind %||% "table", paste(which(bad), collapse = ", ")))
  }
  unlist(strsplit(vapply(st, as.character, ""), "\n", fixed = TRUE))
}

# Does a table's own data code (`steps`, .content_r_steps()) leave its ARD, `ard`, and
# not `data`?  The rule the program's data part has (.rp_makes_data())
.own_code_leaves_ard <- function(output, steps) {
  identical(output$kind, "table") && identical(output$data$source, "code") && length(steps) > 0L &&
    !.rp_makes_data(paste(steps, collapse = "\n"))
}

#' The line that normalizes a table's ARD
#'
#' A table's program makes `data` from its rows of the study ARD with
#' [rtfreporter::normalize_ard()] before the plan.  What the normalization
#' needs to know is the report's, so it is written from its definitions:
#' the nested variables of its `hierarchical` analysis (the ARD
#' definition's `variables`, `AEBODSYS | AEDECOD`) as its `hierarchy` --
#' each level's own row, SOC and PT, with its counts -- and the row of the
#' hierarchy's overall counts (the table definition's
#' `tables$overall_label`, "Subjects with at least one TEAE", from the
#' analysis's `args` `over_variables = TRUE`) as its `overall`; and the
#' parallel subgroups stacked into one pair of keys (`tables$stack`,
#' `subgroup = ALL, SEX, AGEGR1`) as its `stack` (with the `stack_sep` and
#' `stack_nest` of `tables`).  A report with none:
#' `data <- normalize_ard(ard)`.  An `overall_label` with no hierarchical
#' analysis in `ard_spec` (or no `ard_spec`) is an error.
#'
#' @param spec A table definition ([tfl_read_table_spec()], [tfl_table_spec()]).
#' @param ard_spec The ARD definition ([tfl_ard_spec()]), for the
#'   hierarchy; `NULL` for none.
#' @param output_id The table, when the definitions have several.
#' @param ard,data The names of the ARD and of the normalized data.
#' @return The line, one string.
#' @examples
#' sp <- tfl_table_spec(tables = data.frame(
#'   output_id = "T-2", cols = "TRTA", rows = "group1 = AEBODSYS",
#'   overall_label = "Subjects with at least one TEAE"))
#' ard <- tfl_ard_spec(list(
#'   datasets = data.frame(dataset = "ADAE", path = "adae.rds"),
#'   populations = data.frame(population_id = "SAF", dataset = "ADAE"),
#'   analyses = data.frame(output_id = "T-2", analysis_id = "AE",
#'                         method = "hierarchical", dataset = "ADAE", by = "TRTA",
#'                         variables = "AEBODSYS | AEDECOD",
#'                         population_id = "SAF",
#'                         args = "over_variables = TRUE")))
#' tfl_normalize_code(sp, ard, "T-2")
#' @export
tfl_normalize_code <- function(spec, ard_spec = NULL, output_id = NULL,
                               ard = "ard", data = "data") {
  sp <- .ard_spec_scope(.as_spec(spec, "table", "tfl_normalize_code"), output_id)
  a <- .normalize_spec_args(sp, ard_spec, output_id %||% attr(sp, "output_id"),
                            "tfl_normalize_code")
  layers_code <- function(v) {
    if (!is.list(v)) return(vec_code(v))
    paste0("list(", paste(vapply(v, function(p)
      if (length(p) == 1L) q(p) else vec_code(p), ""),
      collapse = ", "), ")")
  }
  args <- c(ard,
            if (!is.null(a$hierarchy)) paste("hierarchy =", vec_code(a$hierarchy)),
            if (!is.null(a$overall)) paste("overall =", q(a$overall)),
            if (!is.null(a$stack)) paste0("stack = list(", paste(
              sprintf("%s = %s", names(a$stack), vapply(a$stack, layers_code, "")),
              collapse = ", "), ")"),
            if (!is.null(a$stack_sep))
              paste("stack_sep =", q(a$stack_sep)),
            if (isTRUE(a$stack_nest)) "stack_nest = TRUE")
  sprintf("%s <- normalize_ard(%s)", data, paste(args, collapse = ", "))
}

# A table's normalize_ard() arguments from its definition: its tables row
# (overall_label, stack, stack_sep, stack_nest) and its hierarchical
# analysis in the ARD definition (hierarchy), as R values; none given, an
# empty list (normalize_ard() with its defaults).  `guess`: with no ARD
# definition for the table, the hierarchy its rows and label say, as the
# spec files' converter takes it (.conv_normalize_args()).
.normalize_spec_args <- function(sp, ard_spec, id, fn, guess = FALSE) {
  t <- sp$tables
  lab <- if (nrow(t) && "overall_label" %in% names(t)) t$overall_label[1L] else NA
  lab <- if (!is.na(lab) && nzchar(trimws(lab))) trimws(lab)
  stk <- if (nrow(t) && "stack" %in% names(t)) t$stack[1L] else NA
  stk <- if (!is.na(stk) && nzchar(trimws(stk)))
    .ard_spec_stat_groups(stk, "stack", "layer", "subgroup = ALL, SEX, AGEGR1, AGEGR1 * SEX")
  # a layer `AGEGR1 * SEX` is the variables crossed: then the layers are a list
  if (!is.null(stk)) stk <- lapply(stk, function(v) {
    parts <- lapply(strsplit(v, "*", fixed = TRUE), trimws)
    if (all(lengths(parts) == 1L)) unlist(parts) else parts
  })
  sep <- if (nrow(t) && "stack_sep" %in% names(t)) t$stack_sep[1L] else NA
  sep <- if (!is.na(sep) && nzchar(sep)) .ard_spec_unquote(sep)
  nest <- nrow(t) && "stack_nest" %in% names(t) &&
    toupper(trimws(as.character(t$stack_nest[1L]))) %in% "TRUE"
  hier <- character()
  if (!is.null(ard_spec)) {
    an <- ard_spec$analyses
    an <- an[!is.na(an$output_id) & an$output_id %in% id &
               an$method %in% c("hierarchical", "cards::ard_stack_hierarchical",
                                "cards::ard_stack_hierarchical_count"), , drop = FALSE]
    if (nrow(an)) hier <- .split_bar(an$variables[1L])
    # no label of the table's own: its records' "any" row (over_variables)
    if (nrow(an) && is.null(lab) && !is.na(an$records[1L] %||% NA) &&
        grepl("over_variables\\s*=\\s*TRUE", an$args[1L] %||% "")) {
      lab <- .records_any_label(.records_sheet(ard_spec), an$records[1L])
    }
  }
  if (guess && !length(hier) && length(id) == 1L) {
    g <- .conv_normalize_args(sp, ard_spec, id)$hierarchy
    if (length(g)) hier <- g
  }
  if (!is.null(lab) && !length(hier)) {
    .ard_stop(sprintf(paste0(
      "%s(): %s has an `overall_label` (%s) but no ",
      "hierarchical analysis%s: the overall row is a hierarchy's."),
      fn, id %||% "the table", sQuote(lab),
      if (is.null(ard_spec)) " (give `ard_spec`)" else " in the ARD definition"))
  }
  out <- list()
  if (length(hier)) out$hierarchy <- hier
  if (!is.null(lab)) out$overall <- lab
  if (!is.null(stk)) {
    out$stack <- stk
    if (!is.null(sep)) out$stack_sep <- sep
    if (isTRUE(nest)) out$stack_nest <- TRUE
  }
  out
}

#' A table's plan from its definition
#'
#' Builds the [rtfreporter::table_plan()] a table definition stands for: the roles of its
#' `tables` sheet go into `table_plan()`, and the other sheets become the
#' plan's first layers through the same verbs [tfl_table_code()] writes ---
#' so a verb written afterwards still wins, which is how one report departs
#' from the study's workbook in a line of code.  The data comes first, so it
#' pipes.
#'
#' @param data The normalized ARD, as [rtfreporter::table_plan()] takes it.
#' @param spec A table definition ([tfl_read_table_spec()],
#'   [tfl_table_spec()]).
#' @param output_id The table, when the definition has several.
#' @param ... Roles for [rtfreporter::table_plan()] (`cols`, `rows`, `label`,
#'   `stat`, `show_keys`); one given here wins over the workbook's.
#'   Everything else is a layer (an error here): add its verb after this call.
#' @return An [rtfreporter::table_plan()].
#' @seealso [tfl_table_code()], the same steps as code.
#' @examples
#' if (requireNamespace("cards", quietly = TRUE) &&
#'     requireNamespace("rtfreporter", quietly = TRUE)) {
#'   spec <- tfl_read_table_spec(system.file("extdata", "ard-spec", "DM.xlsx",
#'                                           package = "tflspec"))
#'   ard <- cards::ard_stack(adsl[adsl$SAFFL == "Y", ], .by = TRT01A,
#'                           cards::ard_continuous(variables = AGE),
#'                           cards::ard_categorical(variables = c(AGEGR1, SEX)))
#'   plan <- suppressMessages(tfl_table_plan(rtfreporter::normalize_ard(ard), spec))
#'   # this report's own change, under what the spec says
#'   plan <- rtfreporter::plan_paginate_rows(plan, max_rows = 40)
#'   head(suppressMessages(rtfreporter::plan_apply(plan, "table")))
#' }
#' @export
tfl_table_plan <- function(data, spec, output_id = NULL, ...) {
  sp <- .ard_spec_scope(.as_spec(spec, "table", "tfl_table_plan"), output_id)
  roles <- .plan_spec_roles(sp)
  dots <- list(...)
  other <- setdiff(names(dots) %||% rep("", length(dots)), .plan_role_names)
  if (length(other)) {
    .ard_stop(sprintf(paste0(
      "tfl_table_plan(): %s %s not a role.  The roles are %s; anything ",
      "else is a layer:
  pipe the plan into its verb, e.g. ",
      "plan_cells(stats = \"rows\", notes = FALSE)."),
      paste(sQuote(other), collapse = ", "),
      if (length(other) > 1L) "are" else "is",
      paste(.plan_role_names, collapse = ", ")))
  }
  # the items, with the ones the sheets cannot say (the tables row's
  # content_more: an R value, a verb no sheet holds) each in its place, as
  # tfl_table_code() writes them -- the app's preview is the program's plan,
  # not the sheets' part of it.  normalize_ard() is the data's: `data` comes
  # normalized
  base <- .plan_content_items(sp)
  items <- .plan_content_more(base, sp$tables)
  items <- Filter(function(it) !.card_is_data_step(it$fn), items)
  if (length(items) && .card_is_head(items[[1L]]$fn, "table")) {
    # (a table_plan() the tables row cannot say, whole in content_more: its roles)
    if (!identical(items[[1L]], base[[1L]])) {
      roles <- lapply(.content_calls(items[1L])[[1L]]$args, .spec_eval, env = emptyenv())
    }
    items <- items[-1L]
  }
  for (r in names(dots)) if (!is.null(dots[[r]])) roles[[r]] <- dots[[r]]
  p <- do.call(rtfreporter::table_plan, c(list(data), roles), envir = .spec_run_env())
  for (st in .content_calls(items)) {
    p <- .spec_apply(.spec_fun(st$fun), st$args, first = p, call_env = .spec_ard_env(st, data))
  }
  p
}
