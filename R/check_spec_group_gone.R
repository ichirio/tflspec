# tfl_check_spec(adam = ): a group of the report's `by` variable that has subjects in the
# report's population and no record the report shows, where the template then leaves the
# group out of the output (a page, a curve, a legend entry).  A warning with the numbers of
# subjects, no subject named.  The tables that print the group's column with zeros are not in
# the list.  Only where the data are known here: not of a data row made by `code` or `then`.
# Not of a group the report's own condition on the variable leaves out (two of three groups
# compared), unless that condition names a value the data does not have (a slip in typing).

# The templates that leave such a group out, each with what then is not there (spec 3-1-21, SR1527).
# One short list with the reason beside each: a mend takes its template off the list.
.group_gone_templates <- c(
  t_listing_summary = "on the listing: its page is not made",
  f_km = "in the figure: it has no curve, no legend entry and no row of the risk table",
  f_km_fn = "in the figure: it has no curve, no legend entry and no row of the risk table",
  f_trend = "in the figure: it has no line and no legend entry",
  f_box = "in the figure: it has no box and no legend entry",
  f_scatter_ref = "in the figure: it has no points and no legend entry",
  # (a group with records and no event keeps its row since the forest-no-event work; one with no record at all does not)
  f_forest_hr = "in the figure: its row is not drawn")

# (their sentences, on the list of the sentences an app translates: one for each
# ending, and one more where the condition names a value the data does not have)
.check_sentences <- c(.check_sentences, local({
  what <- unique(unname(.group_gone_templates))
  one <- paste0("the group %s of %s has %s subject%s in the report's population and no record that the report shows: ",
                "it is not ", what, ".")
  slip <- " The report's condition on %s names %s, which the data does not have."
  c(stats::setNames(one, paste0("group_gone_", seq_along(what))),
    stats::setNames(paste0(one, slip), paste0("group_gone_", seq_along(what), "_slip")))
}))

.check_group_gone_rows <- function(study, adam, ids, outs, get_df = NULL) {
  if (is.null(adam) || isFALSE(adam) || is.null(study$dir) || !length(ids)) return(.check_rows())
  tpl <- function(id) sub("^.*/", "", as.character(outs[[id]]$template$name %||% ""))
  ids <- Filter(function(id) tpl(id) %in% names(.group_gone_templates), ids)
  if (!length(ids)) return(.check_rows())
  x <- tryCatch(suppressMessages(suppressWarnings(.check_ard_spec(study))), error = function(e) NULL)
  if (is.null(x)) return(.check_rows())
  get_df <- get_df %||% .ne_na_reader(study, adam)
  if (is.null(get_df)) return(.check_rows())
  ads <- .adata_sheet(x)
  subj <- .subject_key(x)
  rows <- list(.check_rows())
  for (id in ids) {
    by <- unlist(outs[[id]]$template$args$by, use.names = FALSE)
    ad <- .adata_of(ads, id)
    recs <- if (nrow(ad)) ad$data_id[!is.na(ad$subjects_in)]
    if (!length(by) || !length(recs)) next
    said <- tryCatch(.group_gone_report(x, ad, recs, by, get_df, subj, .group_gone_templates[[tpl(id)]]),
                     error = function(e) list())
    for (m in said) rows[[length(rows) + 1L]] <- .check_say(
      m$template, m$args, output_id = id, part = "data", item = "by", level = "warning")
  }
  do.call(rbind, rows)
}

# The sentences (template and values) of one report, one for each group: its records' data rows `recs`, the variables `by`
.group_gone_report <- function(x, ad, recs, by, get_df, subj, what) {
  # (the rows of a data row: its dataset kept by the conditions and the subject sets)
  kept <- function(d) {
    ds <- .adata_dataset(ad, d)
    if (is.na(ds)) return(NULL)
    df <- get_df(ds)
    df <- if (is.data.frame(df)) .n_keep(df, .n_rows_where(x, ad, list(data = d), ds))
    if (!is.null(df)) .n_keep_subjects(df, .n_subject_sets(x, ad, list(data = d), ds), subj, get_df)
  }
  s <- .adata_subjects_of(ad, recs[[1L]])
  if (is.null(s) || is.na(s)) return(character())
  sd <- kept(s)
  if (is.null(sd) || !subj %in% names(sd)) return(character())
  rl <- lapply(recs, kept)
  if (any(vapply(rl, is.null, NA)) || any(vapply(rl, function(r) !subj %in% names(r), NA))) return(character())
  out <- list()
  for (v in by) {
    if (!v %in% names(sd) || any(vapply(rl, function(r) !v %in% names(r) && !v %in% names(sd), NA))) next
    # (a variable the records have is the records'; else the subjects')
    have <- unique(unlist(lapply(rl, function(r) as.character(if (v %in% names(r)) r[[v]] else sd[[v]][match(r[[subj]], sd[[subj]])]))))
    g <- as.character(sd[[v]])
    ok <- !is.na(g) & nzchar(trimws(g))
    own <- .group_conditions(unlist(lapply(recs, function(d) .n_rows_where(x, ad, list(data = d), .adata_dataset(ad, d)))), v)
    there <- unlist(lapply(c(s, recs), function(d) as.character(get_df(.adata_dataset(ad, d))[[v]])))
    slip <- setdiff(unlist(lapply(own, function(w) lapply(.where_compares(w), `[[`, "values"))), there)
    for (grp in setdiff(unique(g[ok]), have)) {
      left_out <- any(vapply(own, function(w) identical(nrow(.n_keep(stats::setNames(data.frame(grp), v), w)), 0L), NA))
      if (left_out && !length(slip)) next
      n <- length(unique(sd[[subj]][ok & g == grp]))
      key <- paste0("group_gone_", match(what, unique(.group_gone_templates)), if (left_out) "_slip")
      out[[length(out) + 1L]] <- list(
        template = .check_sentences[[key]],
        args = c(grp, v, n, if (n == 1L) "" else "s", if (left_out) c(v, .where_values_text(slip))))
    }
  }
  out
}

# The parts of the conditions `where` (joined by `&`) that ask of the variable `v` alone, as R text
.group_conditions <- function(where, v) {
  parts <- function(e) {
    if (is.call(e) && identical(e[[1L]], as.name("("))) return(parts(e[[2L]]))
    if (is.call(e) && identical(e[[1L]], as.name("&"))) c(parts(e[[2L]]), parts(e[[3L]])) else list(e)
  }
  # (a condition that does not read is another check's row)
  e <- unlist(lapply(where, function(w) tryCatch(lapply(as.list(parse(text = w, keep.source = FALSE)), parts),
                                                 error = function(err) list())), recursive = FALSE)
  e <- unlist(e, recursive = FALSE)
  e <- Filter(function(p) identical(all.vars(p), v), e)
  vapply(e, function(p) paste(deparse(p, width.cutoff = 500L), collapse = " "), "")
}
