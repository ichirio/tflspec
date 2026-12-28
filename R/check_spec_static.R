# ============================================================================
#  tfl_check_spec()'s look at a report as written, before any build: what
#  stops the build later with a message far from the cause, or what a
#  draft says twice (the aitest-03 drafts, #534)
# ----------------------------------------------------------------------------
#  - a cell template in Python's percent form, `{p:.1%}`: an error, the
#    tflspec form `{p:.1f%}` in the message;
#  - a figure template's own argument off (`censor_marks: false`) and the
#    same piece added as a layer: an error, one of the two;
#  - a KM figure's time axis label with no unit: a warning;
#  - a listing whose columns all carry a width: a note, the widths to look
#    at (a narrow subject id breaks every record over lines);
#  - plan_digits() by the values of a variable no analysis groups its rows
#    by (`PARAM` where the ARD is by `PARAMCD`): an error, the variables it
#    may name (.check_digit_key_rows(), on the report resolved).
#  - (K27, SR1189) a denominator row that a call splits by a column
#    besides the analysis's groups (its own data row, as cards counts a
#    data-frame denominator by the call's by): a warning, the row of one
#    record a subject to write (.check_den_split_rows(), resolved).
#  - (A2, R5) a figure or listing that reads subjects' records with no
#    analysis set: a warning.
#  - (A2-T Q3, tflspec#997) a report whose data rows carry several sets
#    and that has no BIGN analysis to say which is the report's (a report
#    has one set; a second needs a BIGN analysis): an error.
#  - (A2-T Q6) a template report's own row over the template's subjects row
#    naming another set than its template argument: an error.
#  - (A2, with the study: .check_set_rows()) a set that is none of
#    data.yml's, a data that names an analysis data and a set or dataset
#    beside it: errors; a TOC line naming another set than the report's
#    data: a warning.
# ============================================================================

# A2 R5: the analysis set of a figure or listing (`o`, as written) and of
# its data steps: the rows of the check's frame (.check_rows())
.check_population_rows <- function(o, id, pops) {
  rows <- list(.check_rows())
  add <- function(...) rows[[length(rows) + 1L]] <<- .check_rows(output_id = id, ...)
  # (A2-T Q3, tflspec#997) several sets on the rows that make subjects: the
  # report's is that of the row BIGN reads; no BIGN, the report has no one
  # set (one set a report, canon 11-15; a second needs a BIGN analysis):
  # an error, whatever the heading says (`population_label` names the
  # heading's set, not the data's)
  # (the rows as the ARD program reads them: .data_population()'s)
  as_read <- lapply(.data_rows(o), .entry_pop_inject, .rows_set(o))
  sets <- .rows_sets(as_read)
  if (length(sets) > 1L && is.na(.rows_carried_set(as_read, o[["ard"]][["analyses"]]))) {
    add(part = "data", item = "data$population", level = "error", message = sprintf(paste0(
      "%s %s: its data rows carry several analysis sets (%s) and no BIGN analysis says which is the ",
      "report's: a report has one set; write it on every subjects row (tfl_set_report_set()), or ",
      "add the BIGN analysis of the report's set when the other is a denominator's"),
      o$kind %||% "report", id %||% o$id %||% "", paste(sets, collapse = ", ")))
  }
  if (!identical(o$kind, "figure") && !identical(o$kind, "listing")) return(do.call(rbind, rows))
  d <- if (is.list(o$data)) o$data else list()
  # (Q3) subjects' records -- a listing's records row, a data row of a
  # dataset -- and no analysis set on the data (canon 11-15): on the data, or
  # on its analysis data rows (the report's own ARD's, a template's rows)
  reads <- !is.null(d[["data"]]) || identical(as.character(d[["source"]] %||% ""), "dataset") ||
    any(vapply(.data_rows(o), function(a) !is.null(a[["from"]]), logical(1)))
  row_sets <- unlist(lapply(.data_rows(o), function(a) a[["population"]]))
  if (reads && is.na(.report_set(o)) && !length(stats::na.omit(row_sets))) {
    add(part = "data", item = "data$population", level = "warning", message = paste0(
      "the ", o$kind, " reads subjects' records and has no analysis set: write `population:` on its ",
      "data or its analysis data rows (a population of spec/data.yml)"))
  }
  do.call(rbind, rows)
}

# A2 (the Codex review of 2026-11-26): a report's analysis set against the
# study (`study`, tfl_read_study_spec()'s), `o` as written.  The set its data
# says (.report_set()) is one of data.yml's (.pop_unknown_text(); its data
# rows' sets are the ARD definition's check); a data that reads one of the
# report's analysis data writes no dataset or set beside it (.data_both(),
# the rule of the sheets and of the AI's check); the TOC's line names the set
# the report's data names (the data's wins in the sheets)
.check_set_rows <- function(o, id, study, ro = o) {
  rows <- list(.check_rows())
  add <- function(...) rows[[length(rows) + 1L]] <<- .check_rows(output_id = id, ...)
  pops <- .study_set_ids(study$data)
  d <- o[["data"]]
  map <- if (is.list(d) && !is.null(names(d))) d
  both <- .data_both(map[["data"]], map[["dataset"]], map[["population"]])
  if (length(both)) {
    add(part = "data", item = "data$data", level = "error",
        message = paste("the", o$kind %||% "report", .data_both_text(both)))
  } else if (is.na(.na_scalar(unlist(map[["data"]]))) || !is.null(.listing_map_of(o))) {
    # (a listing's records row that says what its data map said, spec 9-3:
    # its set checked as the map's was)
    m <- .pop_unknown_text(.report_set(o, study$dir), pops)
    if (!is.null(m)) add(part = "data", item = "data$population", level = "error",
                         message = paste("the report's analysis set:", m))
  }
  # the page's set (.report_set()) is one its rows carry, as the
  # ARD program reads them (a subjects row with none takes the report's,
  # .rows_set()): else the page names a set its numbers are not of.  The rows
  # are the resolved report's (`ro`): a template report with a data row of its
  # own has its template's rows too
  op <- .report_set(o, study$dir)
  rs <- .rows_set(o)
  data_rows <- lapply(.data_rows(ro), function(a) {
    .entry_pop_inject(a, rs, .pop_from(study$data$populations %||% list(), rs))
  })
  # (an analysis of a dataset and a set, no analysis data, carries its own)
  carriers <- c(data_rows, Filter(is.list, ro[["ard"]][["analyses"]] %||% list()))
  row_sets <- unique(stats::na.omit(vapply(carriers, function(a) .na_scalar(unlist(a[["population"]])), "")))
  if (!is.na(op) && length(data_rows) && !op %in% row_sets) {
    add(part = "data", item = "data$population", level = "warning", message = sprintf(paste0(
      "the page names analysis set %s and no data row of the report carries it (%s): the numbers are ",
      "not of that set. Give the report's subjects row (`from: ADSL`, no `subjects_in`) no set of its ",
      "own, or the set %s"), op,
      if (length(row_sets)) paste("its rows' sets:", paste(row_sets, collapse = ", ")) else "its rows name none",
      op))
  }
  # (SR1554: the set is carried by a data row, but one nothing reads: the analyses read
  # another of the same dataset with no set, so the numbers are of every subject)
  if (!is.na(op) && length(data_rows) && op %in% row_sets) {
    m <- .set_unread_text(o, ro, data_rows, op)
    if (!is.null(m)) add(rule = "K41", part = "data", item = "data$population", level = "warning", message = m)
  }
  toc <- Filter(function(e) identical(e$id, id), study$toc$outputs %||% list())
  tp <- if (length(toc)) .na_scalar(unlist(toc[[1L]][["population"]])) else NA_character_
  if (!is.na(tp) && !is.na(op) && !identical(tp, op)) {
    add(part = "data", item = "toc$population", level = "warning", message = sprintf(paste0(
      "the TOC says analysis set %s and the report's data %s: the data's is the report's set (the ",
      "sheets and the page take it); write %s in the TOC, or the set the report means on its data"),
      tp, op, op))
  }
  # a TOC line of a report whose data names no set (.planner_set(), any
  # kind): the sheets keep the data as it is, not the TOC's line
  if (!is.na(tp) && is.na(op) && is.na(.planner_set(o, tp, tryCatch(.tpl_spec_of(o), error = function(e) NULL)))) {
    add(part = "data", item = "toc$population", level = "warning", message = sprintf(paste0(
      "the TOC says analysis set %s and the report's data names none: the report reads all subjects, and ",
      "the sheets do not keep the TOC's line; write `population: %s` on its data (a table's: on its ",
      "subjects row, tfl_set_report_set()), or remove it from the TOC"),
      tp, tp))
  }
  do.call(rbind, rows)
}

# The data rows of a report something reads (SR1554): an analysis (`data:`, a
# `denominator`, the `ards:` entries and conditions it holds), content or a
# data map that names a data, and the data a read data is made of -- its
# `from`, `subjects_in`, `join`, the data its code names (.adata_used(), the
# one reader the ARD program takes its rows by).  `rows`: the report's data
# rows (lists with `id`); the ids read, in the rows' order; NULL when nothing
# of the report names a data (a report half written: no analyses yet)
.data_rows_read <- function(ro, rows) {
  ids <- vapply(rows, function(a) .na_scalar(unlist(a[["id"]])), "")
  if (!length(rows) || anyNA(ids)) return(NULL)
  named <- function(x) {
    if (!is.list(x)) return(character())
    nm <- names(x) %||% rep("", length(x))
    unlist(lapply(seq_along(x), function(i) {
      if (nm[[i]] %in% c("data", "denominator")) {
        v <- unlist(x[[i]], use.names = FALSE)
        c(if (is.character(v)) as.character(v), named(x[[i]]))
      } else named(x[[i]])
    }))
  }
  d <- ro[["data"]]
  roots <- unique(c(named(ro[["ard"]][["analyses"]]), named(ro[["content"]]),
                    if (is.list(d) && !is.null(names(d))) unlist(d[["data"]]), named(ro[["ards"]])))
  # (and a data named in R text: a `!r` value, a `rework:`, code that reads it
  # by its id; any text of the report outside its own data rows that parses as
  # R and holds the id as a name -- a read the ARD's reader cannot see)
  texts <- function(x) {
    if (is.character(x)) return(as.character(x))
    if (is.list(x)) return(unlist(lapply(x, texts), use.names = FALSE))
    character()
  }
  rest <- ro[setdiff(names(ro), c("data", "id", "kind", "label", "template", "page", "tokens"))]
  rest[["ard"]] <- rest[["ard"]][setdiff(names(rest[["ard"]]), "analysis_data")]
  code <- unique(c(texts(rest), if (is.list(d) && !is.null(names(d))) texts(d)))
  code <- code[nzchar(code)]
  nm <- unlist(lapply(code, function(x) tryCatch(all.names(parse(text = x, keep.source = FALSE)),
                                                 error = function(e) character())))
  roots <- intersect(unique(c(roots, nm, code)), ids)
  if (!length(roots)) return(NULL)
  col <- function(k) vapply(rows, function(a) .na_scalar(unlist(a[[k]])), "")
  join <- vapply(rows, function(a) {
    j <- a[["join"]]
    if (is.character(j)) paste(j, collapse = "|") else if (is.list(j)) {
      paste0("join(", vapply(j, function(e) .na_scalar(unlist(e[["data"]])), ""), ", x)", collapse = "|")
    } else NA_character_
  }, "")
  ad <- data.frame(data_id = ids, from = col("from"), population_id = col("population"),
                   subjects_in = col("subjects_in"), join = join, code = col("code"),
                   then = col("then"), stringsAsFactors = FALSE)
  .adata_used(ad, data.frame(data = roots, stringsAsFactors = FALSE))
}

# The warning (SR1554) for a report whose page names set `op` that a data row
# carries and nothing reads: the data the analyses read carry none of it, so
# the numbers are of every subject of the dataset.  NULL when the report is
# quiet: a template report, a report whose analyses read no data row of its
# own, a read data that carries the set (itself or in the data it is made
# of), no unread data that has it.  `rows`: the data rows with their sets
# (.entry_pop_inject())
.set_unread_text <- function(o, ro, rows, op) {
  # (a template report: its rows are the template's, read by its own cards)
  tn <- tryCatch(.tpl_spec_of(o)$name, error = function(e) NULL)
  if (!is.null(tn) && !all(grepl("^(page|style|standard)_", basename(.tpl_name_parts(tn))))) return(NULL)
  read <- .data_rows_read(ro, rows)
  if (is.null(read)) return(NULL)
  ids <- vapply(rows, function(a) .na_scalar(unlist(a[["id"]])), "")
  own <- vapply(rows, function(a) .na_scalar(unlist(a[["population"]])), "")
  names(own) <- ids
  ad <- data.frame(data_id = ids, from = vapply(rows, function(a) .na_scalar(unlist(a[["from"]])), ""),
                   population_id = unname(own),
                   subjects_in = vapply(rows, function(a) .na_scalar(unlist(a[["subjects_in"]])), ""),
                   stringsAsFactors = FALSE)
  # (a read data carries the set when its own or the data it keeps subjects of does)
  if (any(vapply(read, function(r) identical(.adata_pop(ad, r), op), NA))) return(NULL)
  # (an analysis of its own set, no analysis data: carries it)
  an <- Filter(is.list, ro[["ard"]][["analyses"]] %||% list())
  if (any(vapply(an, function(a) identical(.na_scalar(unlist(a[["population"]])), op), NA))) return(NULL)
  unread <- setdiff(ids[!is.na(own) & own == op & vapply(rows, .set_row_carries, NA)], read)
  if (!length(unread)) return(NULL)
  # (the set each read data counts: its own, or its subjects')
  eff <- vapply(read, function(r) .adata_pop(ad, r), "")
  shown <- sprintf("%s (%s)", read, ifelse(is.na(eff), "none: all subjects", paste("set", eff)))
  sets <- unique(eff[!is.na(eff)])
  counted <- if (length(sets)) sprintf("of the set %s", paste(sets, collapse = ", ")) else
    "of every subject of the dataset"
  # (the data to change: the one made of the unread one's dataset with no set;
  # none or several: the data the analyses read)
  from <- vapply(rows, function(a) .na_scalar(unlist(a[["from"]])), "")
  names(from) <- ids
  same <- read[is.na(eff) & from[read] %in% from[unread[[1L]]]]
  target <- if (length(same) == 1L) same else "the data the analyses read"
  sprintf(paste0("the page names analysis set %s, but the data the report's analyses read carry none of it: ",
                 "%s. The data with the set, %s, is read by nothing, so the numbers are %s, not of %s. ",
                 "Write `population: %s` on %s and take %s away."),
          op, paste(shown, collapse = ", "), paste(unread, collapse = ", "), counted, op, op, target,
          paste(unread, collapse = ", "))
}

# Every text in a report's content and template arguments, with where it is
# (`r`: an `!r` value, R/check_spec_r_parse.R)
.check_texts <- function(x, at = character()) {
  if (is.character(x)) {
    return(if (length(x)) data.frame(at = paste(at, collapse = "$"), text = as.character(x),
                                     r = inherits(x, "tfl_r"), stringsAsFactors = FALSE))
  }
  if (!is.list(x) || !length(x)) return(NULL)
  nm <- names(x) %||% rep("", length(x))
  # (an item by its function's name: content$plan_cells$args$categorical)
  fn <- vapply(x, function(e) if (is.list(e) && is.character(e$fn)) e$fn[1L] else "", "")
  nm[!nzchar(nm)] <- ifelse(nzchar(fn), fn, as.character(seq_along(x)))[!nzchar(nm)]
  do.call(rbind, lapply(seq_along(x), function(i) .check_texts(x[[i]], c(at, nm[i]))))
}

# The items of a list, nested anywhere, whose `fn` is one of `fns`
.check_items <- function(x, fns) {
  if (!is.list(x)) return(list())
  own <- if (is.character(x$fn) && x$fn %in% fns) list(x)
  c(own, unlist(lapply(unclass(x), .check_items, fns = fns), recursive = FALSE))
}

# Does the report's template (a name, or its spec) have a time axis: both a
# `time_unit` and an `x_label` argument in its definition?  FALSE for a
# template that cannot be read.
.check_has_time_axis <- function(tpl) {
  nm <- if (is.list(tpl)) tpl$name else tpl
  if (!is.character(nm) || length(nm) != 1L || is.na(nm)) return(FALSE)
  d <- tryCatch(tfl_arg_defs(template = nm), error = function(e) NULL)
  !is.null(d) && all(c("time_unit", "x_label") %in% d$name)
}

.check_static_rows <- function(o, id, study = NULL) {
  rows <- list(.check_rows())
  add <- function(...) rows[[length(rows) + 1L]] <<- .check_rows(output_id = id, ...)
  # (a template by name alone, `template: km_simple`, or with its arguments)
  tpl <- o$template
  args <- if (is.list(tpl)) {
    tryCatch(.tpl_spec_of(o)$args, error = function(e) NULL) %||% tpl$args %||% list()
  } else {
    list()
  }
  # (A2-T Q6) the template's set argument and the report's own row over the
  # template's subjects row: one set, written once
  # (a template that cannot be read: said, a note, not passed over)
  tw <- tryCatch(.tpl_set_twice_rows(o, id, study$dir), error = function(e) .check_rows(
    output_id = id, part = "data", item = "data$population", level = "note",
    message = paste("the set of the report's own rows against its template's argument is not checked:",
                    conditionMessage(e))))
  if (!is.null(tw) && nrow(tw)) rows[[length(rows) + 1L]] <- tw
  tx <- .check_texts(list(content = o$content, template = args))
  # {p:.1%}: a precision then `%`, no type between them
  bad <- if (!is.null(tx)) tx[grepl("[{][^{}:]+:[^{}]*[.][0-9]+%[}]", tx$text), , drop = FALSE]
  for (i in seq_len(NROW(bad))) {
    # (Python's form prints a sign; tflspec's `.1f%` does not: the sign after the brace)
    fix <- gsub("(?<=[.][0-9]|[.][0-9][0-9])%[}]", "f%}%", bad$text[i], perl = TRUE)
    add(part = "content", item = bad$at[i], level = "error", message = sprintf(paste0(
      "the cell template \"%s\" is Python's percent form, which the build refuses ",
      "(Unknown format spec): write \"%s\" (`.1f%%`: times 100, one decimal, no %% sign; ",
      "the sign after the brace)"), bad$text[i], fix))
  }
  # every cell template: its statistics, its formats (R/check_spec_cells.R)
  rows[[length(rows) + 1L]] <- .check_cell_rows(o, id)
  # a figure's piece turned off by its argument and added as a layer: a
  # content item (in a named plot too), the piece by its name or by the
  # function that draws it
  fns <- function(x) {
    if (!is.list(x)) return(NULL)
    f <- x[["fn"]]
    c(if (is.character(f) && length(f) == 1L) .schema_fn_name(f), unlist(lapply(x, fns)))
  }
  lay <- if (identical(o$kind, "figure") && is.list(o$content)) fns(o$content)
  if (length(lay)) {
    both <- c(censor_marks = "censor_mark", risk_table = "risk_table")
    drawn <- list(censor_mark = c("censor_mark", "add_censor_mark"),
                  risk_table = c("risk_table", "add_risktable", "tfl_risk_panel"))
    for (a in names(both)) {
      if (isFALSE(args[[a]]) && any(drawn[[both[[a]]]] %in% lay)) {
        add(part = "figure", item = paste0("template$args$", a), level = "error",
            message = sprintf(paste0(
              "`%s: false` and a `%s` layer say opposite things: the figure shows neither. ",
              "Write one: `%s: true` (and no layer), or the layer with no `%s`"),
              a, both[[a]], a, a))
      }
    }
  }
  # a time axis with no unit: a figure whose template has a time axis (a
  # `time_unit` and an `x_label` argument -- the KM figures: f_km, f_km_fn and
  # the samples; the definition says it, not the template's name)
  xl <- args$x_label
  if (identical(o$kind, "figure") && is.character(xl) && length(xl) == 1L && !grepl("(", xl, fixed = TRUE) &&
      .check_has_time_axis(tpl)) {
    add(part = "figure", item = "x_label", level = "warning", message = sprintf(paste0(
      "the time axis \"%s\" has no unit: write it with the data's (AVALU), ",
      "\"%s (Months)\""), xl, xl))
  }
  # a listing whose every column has a width
  if (identical(o$kind, "listing")) {
    lc <- .check_items(o$content, "listing_col")
    w <- vapply(lc, function(it) !is.null(it$args$width), NA)
    if (length(w) > 2L && all(w)) {
      add(part = "content", item = "listing_col(width)", level = "note", message = paste0(
        "every column has a width: check that each is wide enough for its longest value ",
        "(a subject id on one line), or leave the widths to the default"))
    }
  }
  # a figure's or listing's analysis set (A2 R5)
  rows[[length(rows) + 1L]] <- .check_population_rows(o, id, study$data$populations)
  do.call(rbind, rows)
}

# plan_digits() by a row key's value (`PARAMCD: {ALT: 1, BILI: {mean: 2}}`):
# rtfreporter reaches a value through a column of the ARD, and the ARD's row
# columns are its analyses' `by` (and `strata`).  A key given values (a map
# whose names are not statistics) that is none of those -- `PARAM` where the
# analyses are by `PARAMCD`, as param_change's and shift's are -- matches
# nothing and stops the build: an error here, with the variables it may name.
# `ro` is the report resolved (a template's analyses with the report's).  Not
# judged where the ARD's columns cannot be known: no analyses, a report that
# reads a data frame of its own, or an analysis written as code.
.check_digit_key_rows <- function(ro, id) {
  an <- ro$ard$analyses
  if (!identical(ro$kind %||% "table", "table") || !length(an) || !is.list(an) ||
      inherits(an, "tfl_r") || !is.list(ro$content) || inherits(ro$content, "tfl_r") ||
      !identical((if (is.list(ro$data)) ro$data$source) %||% "ard", "ard")) return(NULL)
  coded <- vapply(an, function(a) !is.list(a) || identical(a$method, "custom") || !is.null(a$code), NA)
  if (any(coded)) return(NULL)
  cols <- function(f) unique(unlist(lapply(an, function(a) lapply(unlist(a[[f]]), .split_bar))))
  keys <- setdiff(c(cols("by"), cols("strata")), "")
  vars <- cols("variables")
  stats <- tfl_ard_statistics()$statistic
  # the items that take digits by name: the schema's `dots: {editor: digits}`
  # (plan_digits), not a branch on the function's name (F12)
  dig <- names(Filter(function(s) identical(s$dots$editor, "digits"), tfl_schema()))
  out <- list()
  for (it in Filter(function(i) is.list(i) && isTRUE(i$fn %in% dig), ro$content)) {
    for (k in setdiff(names(it$args), c("", "default", names(tfl_schema(it$fn)$args), keys, vars))) {
      v <- it$args[[k]]
      if (!is.list(v) || is.null(names(v)) || all(names(v) %in% stats)) next
      out[[length(out) + 1L]] <- .check_rows(
        output_id = id, part = "content", item = sprintf("%s(%s)", it$fn, k), level = "error",
        message = sprintf(paste0(
          "%s(%s = ) gives digits by a value of %s, but no analysis groups its rows by %s, ",
          "so it matches nothing and the build stops. Key the digits by a variable of the analyses' ",
          "`by` (%s), each value as the data holds it, the code: `<variable>: {<code>: 1}`"),
          it$fn, k, k, k, if (length(keys)) paste(keys, collapse = ", ") else "none"))
    }
  }
  do.call(rbind, out)
}

# K27 (SR1189, tflspec#1265): a denominator that a call splits by a column
# beyond the analysis's groups.  cards counts a data-frame denominator by
# every by / strata column of the call that the denominator also has, so a
# denominator row with such a column -- the analysis's own data row, or one
# made from it that keeps the column -- gives percentages within each value
# of that column, not of the group's subjects (t_shift's cells by the
# category after baseline over `denominator: rec_sub`).  The analysis's
# groups are its by, strata and the columns of its `analyses: {per: }`.  A
# warning, with the row to write instead.  `ro` is the report resolved; not
# judged where a row's columns are not known (`then`, `code`), nor for a
# denominator that is not one of the report's data rows.
.check_den_split_rows <- function(ro, id) {
  an <- ro$ard$analyses
  if (!length(an) || !is.list(an) || inherits(an, "tfl_r")) return(NULL)
  rows <- .data_rows(ro)
  ids <- vapply(rows, function(r) .na_scalar(unlist(r[["id"]])), "")
  cols <- function(v) unique(unlist(lapply(unlist(v), .split_bar)))
  # the extra columns the denominator row `d` has, as the rows from the
  # analysis's data `own` to it say them: all of them when it is that row or
  # made from it keeping every column; those a narrowing row lists
  # (`distinct`, `keep`); none when not known
  carried <- function(d, own, extra) {
    seen <- character()
    while (!is.na(d) && d %in% ids && !d %in% seen) {
      if (identical(d, own)) return(extra)
      r <- rows[[match(d, ids)]]
      if (!is.null(r[["then"]]) || !is.null(r[["code"]])) return(character())
      kept <- cols(c(r[["distinct"]], r[["keep"]]))
      if (length(kept)) return(intersect(extra, c(kept, cols(r[["add"]]))))
      seen <- c(seen, d)
      d <- .na_scalar(unlist(r[["from"]]))
    }
    character()
  }
  out <- list()
  for (a in Filter(is.list, an)) {
    d <- .na_scalar(unlist(a[["denominator"]]))
    own <- .na_scalar(unlist(a[["data"]]))
    if (is.na(d) || is.na(own) || !d %in% ids || !is.null(a[["code"]])) next
    per <- .item_per_rule(list(analysis_per = .na_scalar(unlist(a[["analysis_per"]]))))$cols
    groups <- c(cols(a[["by"]]), cols(a[["strata"]]), per)
    calls <- Filter(is.list, a[["ards"]] %||% list())
    extra <- setdiff(unlist(lapply(calls, function(k) c(cols(k[["by"]]), cols(k[["strata"]])))), groups)
    split <- carried(d, own, unique(extra))
    if (!length(split)) next
    keys <- paste(c("USUBJID", per), collapse = ", ")
    out[[length(out) + 1L]] <- .check_rows(rule = "K27",
      output_id = id, part = "analysis", item = sprintf("%s$denominator", a[["id"]] %||% "?"),
      level = "warning", message = sprintf(paste0(
        "analysis %s: its denominator %s has %s, a column its calls count by besides the groups (%s), ",
        "so each percentage is of the subjects with the same %s, not of the group's. For the percent of ",
        "the subjects of %s, name a data row of its own, one record a subject%s: ",
        "`{id: <name>, from: %s, distinct: [%s]}`%s"),
        a[["id"]] %||% "?", d, paste(split, collapse = ", "),
        paste(c(groups, if (!length(groups)) "none"), collapse = ", "), paste(split, collapse = ", "), d,
        if (length(per)) paste0(" and ", paste(per, collapse = ", ")) else "", d, keys,
        if ("PARAMCD" %in% groups) {
          ". For a laboratory shift, t_lab_shift or t_lab_shift_grade do this themselves"
        } else ""))
  }
  do.call(rbind, out)
}

# plan_cells() keys that name nothing (spec 9-1-1-11, SR1526; `contnuous:`): rtfreporter
# matches a key to an analysis variable, a stat group, an ARD context, a kind
# (`continuous`, `categorical`) or `default`; a key that is none matches nothing, so its
# cells are not made and no message says so (the run goes on; the whole
# continuous block was gone from the RTF).  An error here, with the near name.
# Where the names cannot be known -- the data steps are R, the data is a dataset or code, an
# analysis is code, a card is the study's own function -- a warning.  No data
# is needed: the names the report writes (every name and word of its
# analyses, data rows, data and the other cards) are the names it knows.
.cell_key_fixed <- c("default", "continuous", "categorical")
# the verbs whose `...` takes cell templates by name: the schema's dots that take `cell_rows()`
# (plan_cells), not a branch on the verb's name (F12)
.cell_fns <- function() names(Filter(function(s) grepl("call<cell_rows>", s$dots$type %||% "", fixed = TRUE), tfl_schema()))
# the contexts the ARD may name (cards' contexts, rtfreporter's table, and the methods' names)
.cell_key_contexts <- function() {
  m <- tryCatch(tfl_ard_methods(), error = function(e) NULL)
  calls <- if (is.data.frame(m)) as.character(m$call) else character()
  # (a method's context is its call's name without the package and `ard_`: cardx's `stats_t_test`,
  # `emmeans_emmeans`; the variables a call names by itself: `makes`, and the package's own
  # functions' in .cell_own_names)
  ctx <- sub("^ard_", "", sub("^.*::", "", calls[grepl("ard_", calls, fixed = TRUE)]))
  makes <- if (is.data.frame(m) && "makes" %in% names(m)) {
    sub("^.*=\\s*", "", trimws(unlist(strsplit(stats::na.omit(as.character(m$makes)), "|", fixed = TRUE))))
  }
  c("attributes", "categorical", "continuous", "dichotomous", "hierarchical", "missing", "total_n",
    "tabulate", "summary", "risk_diff", "survival", "stat_groups",
    if (is.data.frame(m)) as.character(m$method), ctx, makes, unlist(.cell_own_names, use.names = FALSE))
}
# the variables the package's own ARD functions name by themselves (R/ard_catalog.R `makes` has the ones an
# argument decides): ard_adjusted_means()'s records are `adj_mean` and `adj_diff`
.cell_own_names <- list(ard_adjusted_means = c("adj_mean", "adj_diff"))
# every name and word a piece of a report writes
.cell_vocab <- function(x) {
  out <- character()
  walk <- function(v) {
    if (inherits(v, "tfl_unset")) return(invisible())
    if (is.list(v)) {
      out <<- c(out, names(v))
      for (e in v) walk(e)
    } else if (is.character(v)) {
      out <<- c(out, unlist(strsplit(v, "[^A-Za-z0-9_.]+")))
    }
    invisible()
  }
  walk(x)
  unique(out[nzchar(out)])
}
# the plan_cells() items of `content` (a part's too): list(item, own: names the part brings)
.cell_items <- function(content, part_fn = .spec_part$fn) {
  out <- list()
  for (it in if (is.list(content) && !inherits(content, "tfl_r")) content) {
    if (!is.list(it)) next
    if (isTRUE(it$fn %in% .cell_fns())) out[[length(out) + 1L]] <- list(it = it, part = NULL)
    if (identical(it$fn, part_fn) && is.list(it$args$content)) {
      for (q in .cell_items(it$args$content, part_fn)) {
        out[[length(out) + 1L]] <- list(it = q$it, part = it)
      }
    }
  }
  out
}
# the rows of one plan_cells() item: `keys` its names, `vocab` what the report knows,
# `unknown` why the names cannot be known (NULL: they can)
.cell_key_rows_of <- function(keys, vocab, unknown, id, where) {
  keys <- setdiff(keys, c("", "stats", "value", "na", "notes", .cell_key_fixed))
  keys <- keys[!grepl("[{]", keys)]
  known <- unique(c(.cell_key_fixed, vocab, .cell_key_contexts()))
  bad <- setdiff(keys, known)
  if (!length(bad)) return(NULL)
  rows <- lapply(bad, function(k) {
    near <- .near_name(k, c(.cell_key_fixed, vocab, .cell_key_contexts()))
    .check_rows(output_id = id, part = "content", item = sprintf("plan_cells(%s)", k),
                level = if (is.null(unknown)) "error" else "warning",
                message = paste0(
                  sprintf("%s names `%s`: that is none of an analysis variable, a stat group, an ARD context, a kind (%s) or `default`%s, so it matches nothing and its cells are not made; the run goes on and says nothing.",
                          where, k, paste0("`", setdiff(.cell_key_fixed, "default"), "`", collapse = ", "),
                          if (is.null(unknown)) " of this report" else ""),
                  if (!is.na(near)) sprintf(" Did you mean `%s`?", near) else "",
                  if (!is.null(unknown)) paste0(" (A warning: ", unknown, ", so the names cannot be known here.)") else ""))
  })
  do.call(rbind, rows)
}
.check_cell_key_rows <- function(ro, id) {
  if (!identical(ro$kind %||% "table", "table") || !is.list(ro$content) || inherits(ro$content, "tfl_r")) return(NULL)
  items <- .cell_items(ro$content)
  if (!length(items)) return(NULL)
  an <- ro$ard$analyses
  unknown <- NULL
  if (!identical((if (is.list(ro$data)) ro$data$source) %||% "ard", "ard")) {
    unknown <- "the report's data is a dataset or its own code"
  } else if (length(tryCatch(.content_r_steps(ro), error = function(e) "x"))) {
    unknown <- "the report reworks its data with R"
  } else if (inherits(an, "tfl_r") || (length(an) && any(vapply(an, function(a)
      !is.list(a) || identical(a$method, "custom") || !is.null(a$code), NA)))) {
    unknown <- "an analysis is code"
  } else if (!length(an) && !length(.data_rows(ro))) {
    unknown <- "the report's analyses are not in the file"
  } else {
    own <- setdiff(unique(vapply(ro$content, function(i) as.character(i$fn %||% ""), "")), "")
    if (any(!own %in% names(tfl_schema()))) unknown <- "a card is the study's own function"
  }
  strip <- function(content) {
    content <- Filter(function(i) !(is.list(i) && isTRUE(i$fn %in% .cell_fns())), content)
    lapply(content, function(i) {
      if (is.list(i) && identical(i$fn, .spec_part$fn) && is.list(i$args$content)) i$args$content <- strip(i$args$content)
      i
    })
  }
  others <- strip(ro$content)
  vocab <- .cell_vocab(list(ro$ard, .data_rows(ro), ro$data, others))
  out <- lapply(items, function(z) {
    pv <- if (!is.null(z$part)) .cell_vocab(list(z$part$args$data, z$part$args$name)) else character()
    pu <- unknown %||% if (!is.null(z$part) && !identical((z$part$args$data$source %||% "ard"), "ard"))
      "the part's data is a dataset or its own code"
    .cell_key_rows_of(names(z$it$args), c(vocab, pv), pu, id, "plan_cells()")
  })
  do.call(rbind, out)
}

# A template's own plan_cells() keys (the template as written: its params' names
# and defaults, derive, analysis, data and the other cards are what it knows;
# a key with a `{param}` is the user's)
.check_cell_key_template_rows <- function(y, file) {
  if (!is.list(y) || !is.list(y$content)) return(NULL)
  cf <- .cell_fns()
  has <- function(i) is.list(i) && any(names(i) %in% cf)
  cells_of <- function(i) i[[intersect(names(i), cf)[1L]]]
  walk <- function(content) {
    out <- list()
    for (it in content) {
      if (!is.list(it)) next
      if (has(it) && is.list(cells_of(it))) out[[length(out) + 1L]] <- names(cells_of(it))
      pa <- it[[.spec_part$fn]]
      if (is.list(pa) && is.list(pa$content)) out <- c(out, walk(pa$content))
    }
    out
  }
  keysets <- walk(y$content)
  if (!length(keysets)) return(NULL)
  strip <- function(content) {
    content <- Filter(function(i) !has(i), content)
    lapply(content, function(i) {
      pa <- if (is.list(i)) i[[.spec_part$fn]]
      if (is.list(pa) && is.list(pa$content)) i[[.spec_part$fn]]$content <- strip(pa$content)
      i
    })
  }
  others <- strip(y$content)
  vocab <- .cell_vocab(list(y[setdiff(names(y), "content")], others))
  unknown <- if (!is.null(y$data$steps) || identical(y$data$source, "code") || !is.null(y$analysis$code)) {
    "the template reworks its data with R"
  }
  rows <- lapply(keysets, function(k) .cell_key_rows_of(k, vocab, unknown, NA_character_, "plan_cells()"))
  r <- do.call(rbind, rows)
  if (is.null(r)) return(NULL)
  r$part <- "file"
  r$item <- paste0(basename(file), ": ", r$item)
  r
}
