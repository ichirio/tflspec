# tfl_check_spec(adam = ): a nested variable (`nest`) whose rows hold a value
# for a subject outside the parent's level (an ongoing subject with a reason for
# discontinuation).  The missing row of the variable counts only the subjects of
# the parent's level (`missing_under`, .item_missing()); the values are counted
# as they are, so the note says what is outside, nothing is changed.  A data
# check, as the others: the study's data read once each, a condition that
# cannot be run here: no row.

.check_nest_rows <- function(study, adam, ids, get_df = NULL) {
  if (is.null(adam) || isFALSE(adam) || is.null(study$dir)) return(.check_rows())
  x <- tryCatch(suppressMessages(suppressWarnings(.check_ard_spec(study))),
                error = function(e) NULL)
  if (is.null(x)) return(.check_rows())
  a <- .normalize_ard_sheet(x$analyses %||% data.frame(), "analyses")
  if (!nrow(a) || !"missing_under" %in% names(a)) return(.check_rows())
  at <- which(a$output_id %in% ids & !is.na(a$missing_under) & nzchar(trimws(a$missing_under)))
  if (!length(at)) return(.check_rows())
  get_df <- get_df %||% .ne_na_reader(study, adam)
  if (is.null(get_df)) return(.check_rows())
  subj <- .subject_key(x)
  rows <- list(.check_rows())
  for (i in at) {
    ad <- .adata_of(.adata_sheet(x), a$output_id[i])
    ds <- .n_rows_from(x, ad, a[i, ])
    df <- if (!is.na(ds)) get_df(ds)
    if (is.null(df)) next
    df <- .n_keep(df, .n_rows_where(x, ad, a[i, ], ds), id = a$output_id[i], at = paste("analysis", a$analysis_id[i]))
    if (is.null(df)) next
    for (v in .split_bar(a$variables[i])) {
      u <- .item_missing_under(a[i, ], v)
      if (is.null(u) || !all(c(subj, v, u$parent) %in% names(df))) next
      value <- as.character(df[[v]])
      off <- !is.na(value) & nzchar(value) & !as.character(df[[u$parent]]) %in% u$level
      who <- unique(as.character(df[[subj]][off]))
      if (!length(who)) next
      rows[[length(rows) + 1L]] <- .check_rows(
        output_id = a$output_id[i], part = "ard", item = paste("analysis", a$analysis_id[i], "/ nest"),
        level = "note", message = sprintf(paste0(
          "%d subject%s of %s %s a value of %s outside %s = %s (%s: %s); the missing row of %s counts ",
          "the subjects of that level only, the values are counted as they are"),
          length(who), if (length(who) == 1L) "" else "s", toupper(ds),
          if (length(who) == 1L) "has" else "have", v, u$parent, u$level, who[1L],
          value[off][match(who[1L], as.character(df[[subj]][off]))], v))
    }
  }
  out <- do.call(rbind, rows)
  out[!duplicated(out), , drop = FALSE]
}
