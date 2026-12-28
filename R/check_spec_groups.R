# SR1388 (K31, chapter 5-11)
# tfl_check_spec(adam = ): a group the column variable has in the data of the
# report's analysis set that the report's list of groups does not name
# (tflspec#1501).  The lists: the `plan_levels()` item that names the
# variable (the report's, or one a template gives), and the code list the
# report's program puts on it (the report's own `codelists:`, the study's,
# the series').  What the table does with such a group: with a `plan_levels()`
# its column comes behind the listed ones and the Total, nothing said; with
# a code list the program stops (set_levels(): a value its list does not
# have).  One warning a report, saying both sides.
#
# Only where the data are known here: the rows the analyses count, kept by
# the conditions as the program keeps them (.n_keep(), the population's, the
# analysis data's, the analysis's own, and the subjects it is joined to), for
# a variable no `derive` makes (a pooled group -- Total, combined doses --
# is not in the data).  A group no record has that the list names: no row on
# its own, said beside one that is not listed.  A blank or missing value, a
# factor's unused level, a list's label for a code: not a group.

# The groups a list names: its codes and the labels it gives them (a data
# may hold either); `x` a plan_levels() entry or a code list's values (named
# by the code when a label is given)
.groups_listed <- function(x) {
  v <- unlist(x, use.names = TRUE)
  if (is.null(v)) return(NULL)
  unique(c(names(v), as.character(v)))
}

# The codes alone: the names of a named list, else the values
.groups_codes <- function(x) {
  v <- unlist(x, use.names = TRUE)
  if (is.null(v)) return(NULL)
  as.character(if (is.null(names(v))) v else names(v))
}

# The entry of the report's last plan_levels() that names `v`; NULL when none
.groups_plan_levels <- function(content, v) {
  out <- NULL
  for (it in Filter(function(i) inherits(i, "tfl_item"), content)) {
    if (!.schema_fn_name(it$fn %||% "") %in% .levels_card) next
    a <- it$args[[v]]
    if (!is.null(a) && !inherits(a, "tfl_r") && !any(vapply(a, is.list, NA))) out <- a
  }
  out
}
.levels_card <- "plan_levels"

# Which code list a report's variable has, in words: the report's reference
# to a list of the study's (`list` of its rows), its own `codelists:`, else
# the series' (a template's)
.groups_cl_source <- function(o, cl, v) {
  ref <- unique(stats::na.omit(cl$list[cl$variable %in% v]))
  if (length(ref)) return(sprintf("the study's code list `%s`", ref[1L]))
  if (v %in% names(o$codelists)) "the report's code list" else "the series' code list"
}

# The values of `v` the report's analyses count (by `v`), as the data hold
# them; NULL when none can be known here
.groups_in_data <- function(x, ad, ao, v, get_df, subj, anywhere = FALSE) {
  have <- NULL
  used <- character()
  # (`anywhere`: a variable the analysis counts, not only one it splits by)
  reads <- function(k) c(.split_bar(ao$by[k]), if (anywhere) c(.split_bar(ao$strata[k]), .split_bar(ao$variables[k])))
  for (i in which(vapply(seq_len(nrow(ao)), function(k) v %in% reads(k), NA))) {
    if (!length(.n_known_vars(ad, ao[i, ], v, counts = FALSE))) next
    ds <- .n_rows_from(x, ad, ao[i, ])
    if (is.na(ds)) next
    df <- get_df(ds)
    if (!is.data.frame(df) || !v %in% names(df)) next
    df <- .n_keep(df, .n_rows_where(x, ad, ao[i, ], ds), id = ao$output_id[i], at = paste("analysis", ao$analysis_id[i]))
    if (!is.null(df)) df <- .n_keep_subjects(df, .n_subject_sets(x, ad, ao[i, ], ds), subj, get_df)
    if (is.null(df)) next
    have <- c(have, as.character(df[[v]]))
    used <- c(used, ds)
  }
  have <- trimws(have[!is.na(have)])
  if (is.null(have)) return(NULL)
  structure(unique(have[nzchar(have)]), datasets = unique(used))
}

# The sentences of one report (its resolved `o`, its analyses `ao`, their
# analysis data `ad`)
.groups_report <- function(id, o, x, ao, ad, get_df, cl, subj, study) {
  out <- character()
  if (is.data.frame(cl)) cl <- cl[cl$output_id %in% id, , drop = FALSE]
  for (v in .header_n_cols(o$content)) {
    have <- .groups_in_data(x, ad, ao, v, get_df, subj)
    if (!length(have)) next
    lists <- list(
      list(what = "the report's `plan_levels`", entry = .groups_plan_levels(o$content, v),
           now = "A group that is not listed gets its column behind the listed ones and the Total."),
      list(what = .groups_cl_source(o, cl, v), entry = .codelist_levels(cl, id, v)[[v]],
           now = "The program stops at a value its code list does not have."))
    # the define's list, when the study puts it on its data (settings: adam_levels): the program
    # stops at a value it does not have
    dc <- if (!identical(tryCatch(.study_adam_levels(study), error = function(e) "none"), "none")) {
      .define_codes_of(study$adam_meta, v, attr(have, "datasets"))
    }
    if (!is.null(dc)) {
      lists[[length(lists) + 1L]] <- list(
        what = sprintf("the define's code list `%s`", paste(dc$codelists, collapse = "`, `")),
        entry = dc$codes, now = "The program stops at a value its code list does not have.")
    }
    for (l in lists) {
      listed <- .groups_listed(l$entry)
      if (is.null(listed)) next
      miss <- setdiff(have, listed)
      if (!length(miss)) next
      none <- setdiff(.groups_codes(l$entry), c(have, "Total"))
      out <- c(out, sprintf("%s: the data of the analysis set have %s that %s does not list%s. %s",
                            v, paste(miss, collapse = ", "),
                            l$what,
                            if (length(none)) sprintf(" (it lists %s, which no record has)", paste(none, collapse = ", ")) else "",
                            l$now))
    }
  }
  out
}

# The values of `v` in the records a report shows, for a report whose
# analyses do not read it (a listing, a figure): those of its last data rows
# (no other row is made from them), as their conditions, their analysis set
# and their subjects keep them; a variable their dataset does not have, as
# the set of their subjects has it.  A condition that cannot be known here:
# nothing is said.  NULL for none
.values_shown <- function(o, x, ad, v, get_df, subj) {
  have <- NULL
  used <- character()
  joined <- c(ad$from, ad$subjects_in, .adata_joined(ad, ad$data_id), .adata_code_reads(ad, ad$data_id))
  for (id in setdiff(ad$data_id, joined)) {
    r <- list(data = id)
    ds <- .adata_dataset(ad, id)
    df <- if (!is.na(ds)) get_df(ds)
    if (!is.data.frame(df)) next
    df <- .n_keep(df, .n_rows_where(x, ad, r, ds))
    sets <- .n_subject_sets(x, ad, r, ds)
    if (!is.null(df)) df <- .n_keep_subjects(df, sets, subj, get_df)
    if (is.null(df)) next
    if (v %in% names(df)) {
      have <- c(have, as.character(df[[v]]))
      used <- c(used, ds)
      next
    }
    for (st in sets) {
      sd <- .n_keep(get_df(st$dataset), st$where)
      if (is.null(sd) || !v %in% names(sd)) next
      have <- c(have, as.character(sd[[v]][sd[[subj]] %in% df[[subj]]]))
      used <- c(used, st$dataset)
    }
  }
  have <- trimws(have[!is.na(have)])
  if (length(used)) structure(unique(have[nzchar(have)]), datasets = unique(used))
}

# SR1547: the study's own lists a report takes by a variable's name
# (.fold_open_codelists(), attribute `open`): a value the data of the analysis
# set have that the list lacks (it comes after the listed ones: a warning with
# the variable and the values), and a list with none of the data's values (it
# is not applied: a note).  Returns the sentences by level.
.open_lists_report <- function(id, o, x, ao, ad, get_df, subj) {
  out <- list(warning = character(), note = character())
  for (v in names(o$codelists)) {
    cl <- o$codelists[[v]]
    if (!isTRUE(attr(cl, "open"))) next
    have <- .groups_in_data(x, ad, ao, v, get_df, subj, anywhere = TRUE)
    if (!length(have)) have <- .values_shown(o, x, ad, v, get_df, subj)
    # (a numeric column is left alone: nothing to say)
    if (!length(have) || any(vapply(attr(have, "datasets"), function(d) is.numeric(get_df(d)[[v]]), NA))) next
    codes <- vapply(cl, function(r) as.character(r$value), "")
    if (!length(intersect(have, codes))) {
      out$note <- c(out$note, sprintf("%s: the study's code list %s (spec/defaults.yml) has none of the data's values (%s); it is not applied.",
                                      v, v, paste(utils::head(have, 5L), collapse = ", ")))
      next
    }
    miss <- setdiff(have, codes)
    if (length(miss)) {
      out$warning <- c(out$warning, sprintf("%s: the data have %s that the study's code list %s (spec/defaults.yml) does not list; they come after the listed ones.",
                                            v, paste(miss, collapse = ", "), v))
    }
  }
  out
}

# SR1464, SR1483: a risk difference with a control group (`ref_group`) and no
# `compare`, on a column variable whose groups in the data are three or more
# and which the report gives no list of, stops when the program runs (the pairs'
# names cannot be decided): said here with the line to write.  An analysis
# whose `post` asks the helper for one other group (`one_other = TRUE`) is such
# a report.
.groups_compare_report <- function(id, o, x, ao, ad, get_df, subj) {
  if (!"post" %in% names(ao)) return(character())
  out <- character()
  for (i in which(grepl("one_other = TRUE", as.character(ao$post), fixed = TRUE))) {
    ref <- sub('^.*ref_group = "([^"]*)".*$', "\\1", as.character(ao$post[i]))
    v <- .split_bar(ao$by[i])[1L]
    if (is.na(v) || !nzchar(v) || identical(ref, as.character(ao$post[i]))) next
    have <- .groups_in_data(x, ad, ao[i, , drop = FALSE], v, get_df, subj)
    other <- setdiff(have, ref)
    if (length(other) < 2L) next
    out <- c(out, sprintf(paste0("%s: the report compares the groups with %s (ref_group) and writes no `compare`, ",
                                 "and the data have %d other groups (%s): the program stops, the pairs' columns cannot be decided. ",
                                 "Write the line `compare: [%s]` (or give the report's code list of %s)."),
                          v, ref, length(other), paste(other, collapse = ", "), paste(other, collapse = ", "), v))
  }
  unique(out)
}

.check_groups_rows <- function(study, adam, ids, outs, get_df = NULL) {
  if (is.null(adam) || isFALSE(adam) || is.null(study$dir) || !length(ids)) return(.check_rows())
  x <- tryCatch(suppressMessages(suppressWarnings(.check_ard_spec(study))),
                error = function(e) NULL)
  if (is.null(x)) return(.check_rows())
  # (no analyses and no list of the study's own: nothing to look at)
  lists <- length(.study_own_codelists(study$codelists %||% list())) > 0L
  if (!lists && !nrow(x$analyses %||% data.frame())) return(.check_rows())
  # (the data as the files hold them: a define's levels on them would stop at the very value looked for)
  if (!identical(tryCatch(.study_adam_levels(study), error = function(e) "none"), "none")) {
    raw <- study
    raw$study$settings$adam_levels <- "none"
    get_df <- .ne_na_reader(raw, adam)
  } else {
    get_df <- get_df %||% .ne_na_reader(study, adam)
  }
  if (is.null(get_df)) return(.check_rows())
  # (the code lists the reports' programs put on the data, the study's by reference among them)
  cl <- tryCatch(suppressMessages(tfl_report_codelists(study, outputs = outs[ids])),
                 error = function(e) NULL)
  a <- .normalize_ard_sheet(x$analyses, "analyses")
  ads <- .adata_sheet(x)
  subj <- .subject_key(x)
  rows <- list(.check_rows())
  counted <- unique(stats::na.omit(a$output_id))
  for (id in if (lists) ids else intersect(ids, counted)) {
    o <- tryCatch(tfl_resolve_output(outs[[id]], study), error = function(e) NULL)
    if (is.null(o) || !is.list(o$content) || inherits(o$content, "tfl_r")) next
    ol <- tryCatch(.open_lists_report(id, o, x, a[a$output_id %in% id, , drop = FALSE],
                                      .adata_of(ads, id), get_df, subj),
                   error = function(e) list(note = sprintf("the study's code lists were not checked against the data: %s",
                                                           conditionMessage(e))))
    for (lv in c("warning", "note")) {
      if (length(ol[[lv]])) {
        rows[[length(rows) + 1L]] <- .check_rows(rule = "K31", output_id = id, part = "content", item = "codelists",
                                                 level = lv, message = paste(ol[[lv]], collapse = " "))
      }
    }
    if (!id %in% counted) next
    pt <- tryCatch(.param_text_report(id, o, x, a[a$output_id %in% id, , drop = FALSE], get_df),
                   error = function(e) sprintf("PARAM's texts were not checked against the data: %s",
                                               conditionMessage(e)))
    if (length(pt)) {
      rows[[length(rows) + 1L]] <- .check_rows(rule = "K31", output_id = id, part = "content", item = "codelists",
                                               level = "note", message = pt)
    }
    msg <- tryCatch(.groups_report(id, o, x, a[a$output_id %in% id, , drop = FALSE],
                                   .adata_of(ads, id), get_df, cl, subj, study),
                    error = function(e) character())
    cmp <- tryCatch(.groups_compare_report(id, o, x, a[a$output_id %in% id, , drop = FALSE],
                                           .adata_of(ads, id), get_df, subj),
                    error = function(e) character())
    if (length(cmp)) {
      rows[[length(rows) + 1L]] <- .check_rows(rule = "K31", output_id = id, part = "template", item = "compare",
                                               level = "error", message = paste(cmp, collapse = " "))
    }
    if (!length(msg)) next
    rows[[length(rows) + 1L]] <- .check_rows(rule = "K31", output_id = id, part = "content", item = "plan_levels",
                                             level = "warning", message = paste(msg, collapse = " "))
  }
  do.call(rbind, rows)
}
