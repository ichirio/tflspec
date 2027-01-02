# ---- the ARD's analyses as calls: code and run from one list ----------------
#
# An analysis of the ARD definition, as .ard_analysis_call() gives it (the
# call, the steps of its pipe, the Total column), written as the program
# writes it (.ard_call_lines()).

# The analysis's call without `by`: the Total column's, bound under it
.ard_call_no_by <- function(cl) {
  nm <- names(cl$args) %||% rep("", length(cl$args))
  cl$args <- cl$args[nm != "by"]
  cl
}

# the steps after the call, those that are calls (a step that is nothing,
# no format to apply, is left out)
.ard_call_steps <- function(res) {
  Filter(function(s) !is.null(s$fn) || !is.null(s$code), res$steps)
}

# a step as the program writes it: as it was written (a post step), a call,
# or R as it was written
.ard_step_cl <- function(s) {
  if (!is.null(s$text)) return(s$text)
  if (is.null(s$fn)) as.character(s$code) else .call_as_cl(s)
}

# One analysis as code: `name <- data |> call(...) |> steps`, its id (and
# label) a comment above it -- what .ard_analysis_lines() writes, for an
# analysis that is a call (not a custom one's code, not a subject flag).
.ard_call_lines <- function(res, r, data, name) {
  node <- .call_as_cl(res$call)
  comment <- .as_comment(if (is.na(r$label)) r$analysis_id else sprintf("%s: %s", r$analysis_id, r$label))
  if (isTRUE(res$overall)) {
    comment <- c(comment, "# (and the Total column: the same call without `by`)")
    # (the Total counts the subjects of the groups only: a value of `by`)
    node0 <- .den_by_shown(.call_as_cl(.ard_call_no_by(res$call)), res$by)
    once0 <- if (!is.null(res$once)) {
      res$once$args <- res$once$args[!unlist(res$once$args) %in% .split_bar(res$by)]
      res$once
    }
    node <- .cl("dplyr::bind_rows", list(.piped(node, data, pre = res$once),
                                         .piped(node0, data, pre = list(
                                           .once_values(r, res$by), .by_shown_step(res$by),
                                           .once_records(utils::modifyList(r, list(by = NA))), once0))))
  }
  steps <- lapply(.ard_call_steps(res), .ard_step_cl)
  pre <- c(if (!is.null(res$shown_by)) list(.once_values(r, res$shown_by), .by_shown_step(res$shown_by), .once_records(r)),
           if (!isTRUE(res$overall)) list(res$once), list(.lsmeans_step(r)))
  c(comment, .data_pipe(name, node, data, steps, pre = pre))
}

# ---- the study's ARD definition from its spec files ------------------------

# A report whose template did not fill in (tfl_sheets_from_spec(): `bad`, its
# messages named by report) stops what makes a result for it: all of them
# when `output_id` is NULL, else those asked for.  The sheets of the app's
# view only warn, so that one bad report does not close a study.
.stop_not_expanded <- function(bad, output_id = NULL) {
  if (length(output_id)) bad <- bad[names(bad) %in% output_id]
  if (!length(bad)) return(invisible())
  stop(structure(class = c("tflspec_not_expanded", "error", "condition"),
                 list(message = paste(c(sprintf("%s: its template cannot be filled in, so its ARD is not made.",
                                                paste(names(bad), collapse = ", ")),
                                        sprintf("  %s: %s", names(bad), bad)), collapse = "\n"),
                      call = NULL, bad = bad)))
}

# A YAML study's ARD definition (its data catalog and each report's
# `ard.analysis_data` / `ard.analyses`) as the definition the ARD program
# is written from, and the reports' code lists.  The reports in the order
# of the TOC (toc.yml): the program's sections follow it.  `output_id`:
# those reports' rows alone (and the study's own), so that one report's
# mistake stops that report, not every other.
# `asked`: TRUE when a user asks for the reports by their ids (tfl_ard_code(),
# tfl_build_ard()): an id that is no report of the study, and a report whose
# template cannot be filled in, stop.  Else (a preview, a check, a draft not in
# the study's files yet) neither does.
.ard_spec_of_study <- function(study, output_id = NULL, sheets = NULL, any_record = TRUE, outputs = NULL,
                               asked = FALSE) {
  if (is.null(study$dir)) {
    .ard_stop("A YAML study's ARD: read the study with tfl_read_study_spec(dir).")
  }
  # (`sheets`: the study's sheets, when the caller has them already)
  # (a report asked for by its id, nothing else given: its own file's sheets
  # alone, not the whole study's -- the sheets of the others are filtered away
  # below anyway; the checks and the app ask for no id here and keep the
  # whole study's memo)
  one <- if (isTRUE(asked) && is.null(sheets) && is.null(outputs) && !is.null(output_id)) {
    .sheets_of_reports(study, output_id)
  }
  b <- sheets %||% one$sheets %||% .sheets_of_study(study$dir)

  ids <- vapply(study$toc$outputs %||% list(), function(e) e$id %||% NA_character_, "")
  in_toc <- function(d) {
    if (is.null(d) || !nrow(d) || is.null(d$output_id)) return(d)
    k <- match(d$output_id, ids)
    # (a row of no report first, a report the TOC does not list last)
    k[is.na(d$output_id)] <- 0L
    k[is.na(k)] <- length(ids) + 1L
    d[order(k, seq_len(nrow(d))), , drop = FALSE]
  }
  # (a report whose template cannot be filled in has no analyses on the
  # sheets: its ARD is not made, whatever the sheets give for it)
  if (isTRUE(asked)) .stop_not_expanded(attr(b, "not_expanded"), output_id)
  ard <- b$ard
  # (before anything asks whether a key is given: ANY_RECORD, a where)
  for (s in c("analysis_data", "analyses")) ard[[s]] <- .none_left_out(ard[[s]], but = "by")
  # each table report's "subjects with a record" (SR1275), from its reports'
  # kinds (a figure, a listing, a listing with a summary part have none); `any_record = FALSE`: the
  # report's own analyses only (the data checks, which ANY_RECORD would
  # only repeat)
  # (`outputs`: the reports the caller has, .ard_spec_of_output())
  # (the reports asked for are read alone, from their own files; the study's
  # reports all when one is not found that way, to say which there are)
  outs <- outputs %||% one$outputs %||%
    (if (!is.null(output_id)) .read_outputs_some(study$dir, output_id)) %||%
    tfl_read_outputs(study$dir, skip_bad = TRUE)
  # (an id that is no report: said, not an empty result)
  if (isTRUE(asked) && length(missing <- setdiff(output_id, c(names(outs), ids)))) {
    .ard_stop(sprintf("the study has no report %s. Its reports: %s.",
                      paste0("'", missing, "'", collapse = ", "),
                      if (length(outs)) paste(names(outs), collapse = ", ") else "(none)"))
  }
  if (isTRUE(any_record)) {
    # (`output_id`: those reports alone -- the rows of the others are
    # dropped below anyway; each report resolved for every one made a check
    # of n drafts n x reports, tflspec#1357)
    a <- ard$analyses
    ar_outs <- outs
    if (!is.null(output_id)) {
      if (!is.null(a) && nrow(a) && !is.null(a$output_id)) {
        a <- a[is.na(a$output_id) | a$output_id %in% output_id, , drop = FALSE]
      }
      ar_outs <- Filter(function(o) isTRUE(o$id %in% output_id), outs)
    }
    ard$analyses <- .any_record_rows(a, ar_outs, study, b$table$tables)
  }
  for (s in c("objects", "analysis_data", "analyses")) ard[[s]] <- in_toc(ard[[s]])
  if (!is.null(output_id)) {
    for (s in c("objects", "analysis_data", "analyses")) {
      d <- ard[[s]]
      if (is.null(d) || !nrow(d) || is.null(d$output_id)) next
      ard[[s]] <- d[is.na(d$output_id) | d$output_id %in% output_id, , drop = FALSE]
    }
  }
  # a table's analyses have its columns' by
  p <- .by_needed_problems(.normalize_ard_sheet(ard$analyses, "analyses"), b$table$tables,
                            ards = ard$ards)
  if (nrow(p)) {
    .spec_stop(paste(c("The ARD definition is not valid:", p$message), collapse = "\n  "),
               p, "tflspec_ard_spec_error")
  }
  # the study's rounding, for cards' formats in the ARD program's setup
  rnd <- .study_rounding(study, default = FALSE)
  if (!is.null(rnd) && !"rounding" %in% ard$study$key) {
    ard$study <- rbind(ard$study, data.frame(key = "rounding", value = rnd, stringsAsFactors = FALSE))
  }
  # (the study's format sets, settings.format_sets: what a set's name in an
  # analysis's formats reads, R/format_sets.R)
  ard$format_sets <- .study_format_sets(study)
  spec <- .tfl_ard_spec(ard, blank_notes = FALSE)
  # (a list that no step of its report uses: a warning, once)
  .cl_unused_warn(if (is.null(output_id)) outs else Filter(function(o) isTRUE(o$id %in% output_id), outs), study)
  codelists <- .report_codelists(study, outs, b$table$codelists, output_id, spec = spec,
                                 not_expanded = names(attr(b, "not_expanded")))
  attr(codelists, "asked") <- NULL
  # (a nested variable's missing row: the parent's level as the table prints it,
  # as the code the data hold)
  if ("missing_under" %in% names(spec$analyses)) {
    spec$analyses$missing_under <- .missing_under_codes(spec$analyses, .study_codelists(study), codelists)
  }
  # (the study's ADaM metadata, for the datasets of its catalog: the levels
  # study$adam has, which the program's own reads put on too, and its
  # fingerprint counts)
  spec$adam_meta <- .adam_meta_used(study)
  # (the figures none of whose items makes an ARD: they have no part in the
  # study's, SR1204)
  no_ard <- .figs_no_ard(spec$analyses, outs)
  if (length(no_ard)) spec$no_ard <- no_ard
  # (the figures: their program makes the values and the models it draws)
  spec$figures <- .fig_ids(outs)
  list(spec = spec, codelists = codelists)
}

# The ARD definition and code lists the data part of the report `output` is
# written from: `output` as it is given, not its file -- a report edited or
# made in the session and not saved yet reads its own rows (its file's were
# read: an edited condition was left out, and a new report's data was not
# found, tflplanner#1203).  No other report's rows are read
.ard_spec_of_output <- function(output, study) {
  if (!inherits(study, "tfl_study_spec")) return(.ard_spec_of_study(study, output_id = output$id))
  outs <- stats::setNames(list(output), output$id)
  .ard_spec_of_study(study, output_id = output$id, outputs = outs,
                     sheets = tfl_sheets_from_spec(study, outs, templates = "expand"))
}

# The figures of `outputs` with analysis items (`a`) none of which makes an
# ARD: only values and models, objects of the figure itself
.figs_no_ard <- function(a, outputs) {
  if (is.null(a) || !nrow(a)) return(character())
  ids <- intersect(unique(a$output_id), .fig_ids(outputs))
  ids[!vapply(ids, function(id) any(.items_make_ard(a[a$output_id %in% id, , drop = FALSE])), NA)]
}

# ---- the subjects with a record (SR1275) ------------------------------------

# The analysis every table report's ARD carries (spec 7-1-8-3): the subjects
# of each group with a record of the data its analyses read, after the data
# rows' filters (n, N, p a group; n 0 when there is none).  The report reads
# it to say a table of no record (3-1-13-2) and never prints it (3-1-13-4,
# bign_drop()).  Reserved, as BIGN.
.any_record_id <- "ANY_RECORD"

# Of a table's columns (`table_plan(cols = )`, as the tables sheet has them) the
# data's own: the groups an analysis can have.  Not those the ARD has and the
# data have not: a table with only statistics across, `cols: .stat_group`,
# has no group
.table_group_cols <- function(cols) {
  cols <- trimws(strsplit(as.character(cols), "[,|]")[[1L]])
  cols[!is.na(cols) & nzchar(cols) & !grepl("^\\.|^variable(_level)?$|^stat_(name|label)$|^context$", cols)]
}

# The analyses sheet `a` with the row of each table report of `outputs` that
# needs one (SR1275): a table of the ARD (not one whose rows are a
# dataset's records, a listing with a summary part -- t_listing_summary,
# t_pk_conc --: its part reads the ARD as it is and would print the row),
# with or without BIGN, that has an analysis besides BIGN making an ARD.
# None when the ARD has the number already: a nested count whose first row
# (over_variables = TRUE, t_hierarchy's "subjects with at least one
# event") counts the same subjects, or analyses that read exactly BIGN's
# subjects (its data row and set, no condition of their own: demog), whose
# count is BIGN's N.  records_none() reads whichever the report has.  The
# row is the method `subjects` on the first analysis that reads other
# records: its data row, set and condition (a data row of the set's whole
# subjects is its own base, .any_record_whole_set()); its groups are
# BIGN's, else the table's first column, else none (one row).  A report
# that has an analysis of that id already stops, naming it.  `study`: to
# read a template report's own kind of data; `tables`: the tables' columns.
.any_record_rows <- function(a, outputs, study = NULL, tables = NULL) {
  if (is.null(a) || !nrow(a) || is.null(a$output_id)) return(a)
  for (cn in c("label", "method", "by", "statistics")) if (!cn %in% names(a)) a[[cn]] <- NA_character_
  of_ard <- function(o) {
    if (!identical(o$kind, "table")) return(FALSE)
    if (is.null(o$template) || is.null(study)) return(.bign_applies(o))
    # (a template report resolved once in a pass: R/outputs_once.R)
    .any_record_once(o, study, function() {
      o <- tryCatch(suppressMessages(suppressWarnings(tfl_resolve_output(o, study))),
                    error = function(e) o)
      isTRUE(.bign_applies(o))
    })
  }
  # (only the reports with rows in `a`: the others add none, and their
  # resolve is the slow part)
  has <- unique(a$output_id[!is.na(a$output_id)])
  ids <- unlist(lapply(outputs, function(o) if (isTRUE(o$id %in% has) && of_ard(o)) o$id))
  col <- function(d, cn) if (cn %in% names(d)) as.character(d[[cn]]) else rep(NA_character_, nrow(d))
  # (a cell with no value: NA, or an empty list cell)
  none <- function(d, cn) {
    if (!cn %in% names(d)) return(rep(TRUE, nrow(d)))
    v <- d[[cn]]
    if (is.list(v)) vapply(v, function(e) !length(e) || all(is.na(e)), NA) else is.na(v)
  }
  add <- list()
  for (id in intersect(unique(a$output_id), ids)) {
    r <- a[a$output_id %in% id, , drop = FALSE]
    # (a template that counts them itself: where its analyses' data are the
    # set's subjects, with a record or without (t_response), the records are another data row)
    mine <- r[r$analysis_id %in% .any_record_id, , drop = FALSE]
    if (nrow(mine) == 1L && mine$method %in% "subjects") next
    if (nrow(mine)) {
      .ard_stop(sprintf(paste0("report %s: the analysis id %s is reserved for the subjects ",
                               "with a record, which tflspec adds to every table's ARD; ",
                               "give the analysis another id."), id, .any_record_id))
    }
    # (the analyses that make an ARD, and are not a part of another's call)
    own <- .items_make_ard(r) & is.na(col(r, "parent")) & !is.na(col(r, "data"))
    big <- r[r$analysis_id %in% "BIGN", , drop = FALSE]
    rest <- r[own & !r$analysis_id %in% "BIGN", , drop = FALSE]
    if (!nrow(rest)) next
    dat <- col(rest, "data")
    # (BIGN's subjects exactly: its data row, its set, no condition of
    # their own -- BIGN's N is the count, a row the ARD holds already)
    bigs <- if (nrow(big)) {
      dat %in% col(big, "data")[1L] & none(rest, "where") &
        (is.na(col(rest, "population_id")) | col(rest, "population_id") %in% col(big, "population_id")[1L])
    } else rep(FALSE, nrow(rest))
    if (all(bigs)) next
    first <- rest[which(!bigs)[1L], , drop = FALSE]
    data <- col(first, "data")
    # (t_hierarchy: its "any" row is the count already)
    hier <- col(rest, "method") %in% c("hierarchical", "cards::ard_stack_hierarchical") &
      grepl("over_variables\\s*=\\s*(TRUE|T)\\b", col(rest, "args")) & dat %in% data
    if (any(hier)) next
    # (its groups: BIGN's, else the table's first column; none: one row,
    # all the subjects)
    cols <- if (is.data.frame(tables) && nrow(tables) && !is.null(tables$cols)) {
      .table_group_cols(tables$cols[match(id, tables$output_id)])[1L]
    } else NA_character_
    by <- c(if (nrow(big)) col(big, "variables")[1L], cols)
    by <- by[!is.na(by) & nzchar(trimws(by))][1L]
    # (BIGN's own groups, a page variable (`page_by`), come first: each
    # page has its subjects with a record)
    bg <- if (nrow(big)) trimws(strsplit(col(big, "by")[1L], "[,|]")[[1L]]) else character()
    # (`by: []` -- no columns, said so -- is stored as "(none)": no group of BIGN's)
    bg <- bg[!is.na(bg) & nzchar(bg) & !tolower(bg) %in% c("none", "(none)")]
    if (length(bg)) by <- paste(c(bg, by[!is.na(by)]), collapse = " | ")
    # (the analysis's row: its data, set and condition as they are)
    new <- first
    keep <- c("output_id", "data", "dataset", "records", "population_id", "where")
    # (an item of condition rows: its where is a condition row's, not the
    # records')
    if (!none(first, "conditions")[1L] || !none(first, "params")[1L]) keep <- setdiff(keep, "where")
    for (cn in setdiff(names(new), keep)) new[[cn]] <- new[[cn]][NA_integer_]
    new$analysis_id <- .any_record_id
    new$label <- "Subjects with a record"
    new$method <- "subjects"
    new$by <- by
    new$statistics <- "n | N | p"
    add[[length(add) + 1L]] <- new
  }
  if (!length(add)) return(a)
  # (each report's row after its own rows)
  out <- rbind(a, do.call(rbind, add))
  key <- match(out$output_id, unique(a$output_id))
  out[order(key, seq_len(nrow(out))), , drop = FALSE]
}

# Whether a data row is its analysis set's whole subjects: a chain of data
# rows from the set's own dataset, with no condition and no subjects of
# another data on the way (code steps are taken as keeping the rows:
# demog's missing levels).  ANY_RECORD on such a row counts the subjects
# of that row itself (the ARD program's subjects form): no second copy of
# the set for its base
.any_record_whole_set <- function(ad, pops, data) {
  if (is.null(ad) || !nrow(ad) || is.null(pops) || !nrow(pops) || is.na(data)) return(FALSE)
  ch <- .adata_chain(ad, data)
  if (is.null(ch)) return(FALSE)
  rows <- ad[match(ch, ad$data_id), , drop = FALSE]
  na_all <- function(cn) !cn %in% names(rows) || all(is.na(rows[[cn]]))
  if (!na_all("where") || !na_all("subjects_in")) return(FALSE)
  pid <- .adata_pop(ad, data)
  if (length(pid) != 1L || is.na(pid)) return(FALSE)
  ds <- as.character(pops$dataset[match(pid, pops$population_id)])
  length(ds) == 1L && !is.na(ds) && identical(toupper(as.character(rows$from[1L])), toupper(ds))
}

# The ids of the figures of `outputs`
.fig_ids <- function(outputs) {
  as.character(unlist(lapply(outputs, function(o) if (identical(o$kind, "figure")) o$id)))
}

# Whether each analysis row makes an ARD (its type: none said, "ard")
.items_make_ard <- function(a) {
  type <- a$type %||% rep(NA_character_, nrow(a))
  is.na(type) | type == "ard"
}

#' A report's code lists
#'
#' `tfl_report_codelists()` gives the code lists the ARD program of each
#' report is written with: the report's own (`codelists:` in its file, a
#' template's own lists among them), as the sheets' `codelists` rows hold
#' them, the reports in the TOC's order.  No layer gives a report a list.
#' A report that reads a variable the study's own lists (`spec/defaults.yml`
#' `codelists:`) name, and does not define it itself, takes that list by the
#' variable's name in its programs; those are not rows the report wrote, and
#' are not in this result.  The levels of the other ADaM columns come from the
#' study's ADaM metadata (`adam_meta:`, `study$adam`).
#'
#' The ARD holds each row's `value` (the code); its `label` is applied by the
#' report's table plan (`plan_labels`), and by a figure's legend.
#'
#' The ARD side takes the codes only: the ARD program writes each list as
#' its codes in their order (`cl_sex <- c("F", "M")`), and the ARD's
#' fingerprint ([tfl_ard_spec_hash()]) counts the codes, their order and
#' `under`, never a label.  A change of labels alone leaves the ARD up to
#' date; the labels go into the report program's `plan_labels()`.  A
#' report's list that none of its steps uses (its data, analyses, content or
#' figure) is a warning, naming the variable.
#'
#' @param study The study's spec, as [tfl_read_study_spec()] reads it.
#' @param outputs The reports, as [tfl_sheets_from_spec()] takes them: a
#'   list of `tfl_output` named by id.  `NULL` (default): the study's own
#'   files, read as [tfl_sheets_from_yaml()] reads them.
#' @param rows The reports' own code list rows (the sheets' `codelists`,
#'   a template's lists among them), when the caller has them: the sheets are
#'   then not made again.  The result keeps the columns of `rows`, and a row
#'   of a report not in `outputs` stays.  The rows of a variable with a
#'   `list` cell (a reference to one of the study's lists) are made again
#'   from the study's list, whatever their codes and labels say; a list or code
#'   the study has not got stops.  `NULL` (default): made from
#'   `outputs`.
#' @return A data frame of the sheets' `codelists` rows (`output_id`,
#'   `variable`, `value`, `label`, `order`, `under`, `list`: a reference to
#'   one of the study's lists as its rows, the study's codes and labels,
#'   `list` naming it), the reports in the
#'   TOC's order; every row has its report (no `NA` `output_id`), and zero
#'   rows when no report has a list.  [tfl_ard_code()] and [tfl_build_ard()]
#'   write a study's ARD with these.
#' @examples
#' d <- system.file("extdata", "spec-yaml", package = "tflspec")
#' tfl_report_codelists(tfl_read_study_spec(d))
#' @keywords internal
#' @export
tfl_report_codelists <- function(study, outputs = NULL, rows = NULL) {
  if (!inherits(study, "tfl_study_spec")) {
    .ard_stop("tfl_report_codelists(): `study` is a study's spec, tfl_read_study_spec().")
  }
  if (is.null(outputs)) {
    if (is.null(study$dir)) {
      .ard_stop("tfl_report_codelists(): give the reports (`outputs`), or read the study with tfl_read_study_spec(dir).")
    }
    outputs <- tfl_read_outputs(study$dir, skip_bad = TRUE)
  }
  if (is.null(rows)) rows <- tfl_sheets_from_spec(study, outputs, templates = "expand")$table$codelists
  # (`open` and `drop_empty` are marks of the ARD program's own rows, .report_codelists(): not a result)
  .cl_unused_warn(outputs, study)
  out <- .report_codelists(study, outputs, rows)
  attr(out, "asked") <- NULL
  out[setdiff(names(out), c("open", "drop_empty"))]
}

# (`rows`: the reports' own code list rows; `output_id`: only these reports')
.report_codelists <- function(study, outputs, rows, output_id = NULL, spec = NULL, not_expanded = NULL,
                              header_cols = NULL) {
  own <- rows
  if (is.data.frame(own) && nrow(own) && "output_id" %in% names(own)) own <- own[!is.na(own$output_id), , drop = FALSE]
  if (is.null(own)) own <- data.frame(output_id = character())
  for (cn in setdiff(c("output_id", "variable", "value", "label", "order", "under", "list"), names(own))) {
    own[[cn]] <- rep(NA_character_, nrow(own))
  }
  toc_ids <- vapply(study$toc$outputs %||% list(), function(e) e$id %||% NA_character_, "")
  ids <- vapply(outputs, function(o) o$id, "")
  ids_all <- ids
  ord <- order(match(ids, toc_ids, nomatch = length(toc_ids) + 1L), seq_along(ids))
  outputs <- outputs[ord]
  ids <- ids[ord]
  if (!is.null(output_id)) {
    outputs <- outputs[ids %in% output_id]
    ids <- ids[ids %in% output_id]
  }
  # (a report's reference with no rows here: the study must have it all the
  # same; rows with no `list` cell are a list written in place -- a
  # template's report SPEC that adds codes to a reference -- and are the list)
  for (o in outputs) {
    for (v in names(o$codelists)) {
      ref <- o$codelists[[v]]
      if (.cl_is_ref(ref) && !any(!is.na(own$output_id) & own$output_id == o$id & own$variable %in% v)) {
        .cl_ref_rows(ref, v, study$codelists %||% list(), o$id, "tfl_report_codelists()")
      }
    }
  }
  # (each report's own rows; no layer gives a list.  `open`, `drop_empty`: the
  # marks of a study list's rows, a column of every result so results bind)
  own$open <- rep(NA, nrow(own))
  own$drop_empty <- rep(NA, nrow(own))
  made <- lapply(seq_along(outputs), function(i) own[own$output_id == ids[i], , drop = FALSE])
  # (the study's own lists by a variable's name, rows flagged `open`, SR1546:
  # where the ARD definition is given, the ARD program's own rows.  A report
  # whose template cannot be filled in has no analyses to read)
  asked <- list()
  if (!is.null(spec)) {
    made <- lapply(seq_along(made), function(i) {
      if (ids[i] %in% not_expanded) return(made[[i]])
      add <- .lists_asked(function() .report_open_rows(study, spec, outputs[[i]], made[[i]], header_cols[[ids[i]]]))
      asked[[ids[i]]] <<- add$asked
      if (is.null(add$value)) made[[i]] else .rbind_fill(made[[i]], add$value)
    })
  }
  # (a report of the rows that is not among the outputs: kept, last)
  rest <- own[!own$output_id %in% ids_all & (is.null(output_id) | own$output_id %in% output_id), , drop = FALSE]
  out <- Reduce(.rbind_fill, c(made, list(rest)), own[0L, , drop = FALSE])
  rownames(out) <- NULL
  # (a reference's rows are the study's list's, whatever the rows given
  # say; a list or code the study has not got stops, naming it: the sheets
  # keep its cell with no code, the programs written from these rows stop)
  # (attribute "asked": by report, the study's lists its open rows were looked for in)
  structure(.cl_rows_from_study(out, study$codelists %||% list(), "tfl_report_codelists()"), asked = asked)
}

# Two sets of rows in one, a column the other has not got NA
.rbind_fill <- function(a, b) {
  for (cn in setdiff(names(b), names(a))) a[[cn]] <- rep(b[[cn]][NA_integer_], nrow(a))
  for (cn in setdiff(names(a), names(b))) b[[cn]] <- rep(a[[cn]][NA_integer_], nrow(b))
  rbind(a, b[names(a)])
}

# The study's lists a report takes by a variable's name (.open_codelists()),
# as code list rows; NULL for none.  `made`: the rows of its own lists.
# `header_cols`: the columns of the report's column header, when the caller
# has filled its template in already (an app): a table's analyses, data rows
# and lists are then read from the ARD definition `spec` and the report is not
# resolved again.  Without them, and for a listing or a figure (their content
# names variables too), the report is resolved
.report_open_rows <- function(study, spec, o, made, header_cols = NULL) {
  if (!length(.study_own_codelists(.lists_plain(study$codelists) %||% list()))) {
    .lists_ask("*")
    return(NULL)
  }
  resolved <- isTRUE(attr(o, "resolved"))
  if (!resolved && is.null(.tpl_spec_of(o))) return(NULL)
  a <- spec$analyses[spec$analyses$output_id %in% o$id, , drop = FALSE]
  if (!resolved && !is.null(header_cols) && NROW(a) && identical(o$kind, "table")) {
    ad <- .adata_of(.adata_sheet(spec), o$id)
    items <- lapply(seq_len(nrow(a)), function(i) lapply(as.list(a[i, , drop = FALSE]), function(x) {
      if (is.list(x)) x[[1L]] else x[!is.na(x)]
    }))
    cl <- .open_codelists(study, vars = .ard_read_vars(a), own = c(made$variable, names(o$codelists)),
                          levels_vars = if (nrow(ad)) .levels_vars(ad$levels), from = ad$from, items = items,
                          cols = header_cols)
  } else {
    # (one report's definition that is not valid is its own fault, and said
    # in the class a caller of several reports catches)
    if (!resolved) o <- tryCatch(tfl_resolve_output(o, study), error = function(e) {
      class(e) <- unique(c("tflspec_spec_error", class(e)))
      stop(e)
    })
    cl <- o$codelists
    cl <- cl[vapply(cl, function(l) isTRUE(attr(l, "open")), NA)]
  }
  cl <- cl[setdiff(names(cl), made$variable)]
  if (!length(cl)) return(NULL)
  rows <- .codelists_rows(cl, o$id)
  rows$order <- as.character(rows$order)
  rows
}
