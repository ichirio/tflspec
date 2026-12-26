# ============================================================================
#  tfl_check_spec(): a data row's `subjects_by` against the study's data
#  (spec 1-10-3-2)
# ============================================================================
#
#  A records row keeps the subjects of its `subjects_in` by the columns of
#  `subjects_by`: each must be a column of the row's data (its `from`) and of
#  the data of its `subjects_in`, as the join meets them.  Looked at only
#  where the columns are known here: the datasets read from the study's data,
#  with the columns a data row above makes (`add`, `derive`, `join`, its
#  population's and dataset's `derive`).  A data made by `code` or `then`, or
#  one whose `keep` chooses its columns, is not looked at.  A missing column
#  is an `error` row naming the report's data row.
# ============================================================================

.check_subjects_by_rows <- function(study, adam, ids, get_df = NULL) {
  if (is.null(adam) || isFALSE(adam) || is.null(study$dir) || !length(ids)) return(.check_rows())
  x <- tryCatch(suppressMessages(suppressWarnings(.check_ard_spec(study))),
                error = function(e) NULL)
  if (is.null(x)) return(.check_rows())
  ad <- .adata_sheet(x)
  if (!nrow(ad) || is.null(ad$subjects_by)) return(.check_rows())
  todo <- which(ad$output_id %in% ids & !is.na(ad$subjects_by) & !is.na(ad$subjects_in))
  if (!length(todo)) return(.check_rows())
  get_df <- get_df %||% .ne_na_reader(study, adam)
  if (is.null(get_df)) return(.check_rows())
  rows <- list(.check_rows())
  for (i in todo) {
    ad_o <- .adata_of(ad, ad$output_id[i])
    by <- .split_bar(ad$subjects_by[i])
    sides <- list(c(ad$from[i], "the row's data"), c(ad$subjects_in[i], "the data of `subjects_in`"))
    for (s in sides) {
      cols <- .sby_columns(x, ad_o, s[1L], get_df)
      miss <- setdiff(by, cols)
      if (is.null(cols) || !length(miss)) next
      rows[[length(rows) + 1L]] <- .check_rows(
        output_id = ad$output_id[i], part = "ard", item = paste("analysis_data", ad$data_id[i]),
        level = "error", message = sprintf(
          "analysis_data %s / %s: `subjects_by` %s %s not a column of %s (%s)",
          ad$output_id[i], ad$data_id[i], paste(miss, collapse = ", "),
          if (length(miss) > 1L) "are" else "is", s[2L], s[1L]))
    }
  }
  do.call(rbind, rows)
}

# The columns of a dataset or of a report's data row `id` (`ad`: the
# report's rows) as the program makes them; NULL when not known here
.sby_columns <- function(x, ad, id, get_df, seen = character()) {
  if (is.na(id)) return(NULL)
  if (id %in% ad$data_id) {
    if (id %in% seen) return(NULL)
    r <- ad[match(id, ad$data_id), , drop = FALSE]
    if (any(!is.na(c(r$code %||% NA, r$then %||% NA, r$keep %||% NA)))) return(NULL)
    base <- .sby_columns(x, ad, r$from, get_df, c(seen, id))
    if (is.null(base)) return(NULL)
    pd <- x$populations$derive[x$populations$population_id %in% r$population_id]
    return(unique(c(base, .split_bar(r$add), .derive_names(c(r$derive, pd)),
                    .join_names(r$join %||% NA))))
  }
  df <- tryCatch(get_df(id), error = function(e) NULL)
  if (!is.data.frame(df)) return(NULL)
  dd <- x$datasets$derive[toupper(x$datasets$dataset) %in% toupper(id)]
  unique(c(names(df), .derive_names(dd)))
}

# ---- records kept by a group (a crossover): what this version cannot count ----------
#
# `subjects_by` names a column of an item's `by` besides the subject key (a
# subject under several treatments).  This version counts a subject once for
# each group in a Total, and counts some analyses wrongly in the groups
# themselves.  Shown right on the small crossover study counted by hand: the
# methods hierarchical, continuous, categorical (with the population as its
# denominator) and km.  Any other item, and a Total, stop here.
.group_count_ok <- c("hierarchical", "continuous", "categorical", "km")

# The columns of `by` that name the group, for the item `r` of the study `x`;
# none when its records are kept by the subject alone
.group_count_keys <- function(x, r, subj = "USUBJID") {
  ad <- x$analysis_data
  if (is.null(ad) || !NROW(ad) || is.na(r$by %||% NA)) return(character())
  id <- .data_col(r)
  if (length(id) != 1L || is.na(id) || !id %in% ad$data_id) return(character())
  setdiff(intersect(.adata_subjects_by(ad, id, subj), .split_bar(r$by)), subj)
}

# The text of the stop for the item `r`, or NULL when this version counts it
.group_count_message <- function(x, r, subj = "USUBJID") {
  # (ANY_RECORD, the subjects with a record, is kept aside: it only says whether the table is empty)
  if (identical(as.character(r$analysis_id), .any_record_id)) return(NULL)
  keys <- .group_count_keys(x, r, subj)
  if (!length(keys)) return(NULL)
  ad <- x$analysis_data
  den <- r$denominator %||% NA
  den_own <- identical(as.character(r$method), "categorical") && !is.na(den) && den %in% ad$data_id && !is.na(ad$then[match(den, ad$data_id)] %||% NA)
  where <- sprintf("%s / %s", r$output_id, r$analysis_id)
  k <- paste(keys, collapse = ", ")
  if (!as.character(r$method) %in% .group_count_ok || den_own) {
    return(sprintf(paste0("%s: this version cannot count this table when a subject has its records kept by %s (`subjects_by`): ",
                          "a subject under several %s is counted wrongly. ",
                          "Use a later version of tflspec."), where, k, k))
  }
  if (isTRUE(.ard_yes(r$overall %||% NA))) {
    return(sprintf(paste0("%s: the Total column cannot be made when a subject has its records kept by %s (`subjects_by`): ",
                          "this version counts a subject once for each %s in the Total and prints a wrong N and wrong counts. ",
                          "Leave the Total out (`total: false`), or use a later version of tflspec."), where, k, k))
  }
  NULL
}

# The program's line before the item: stops when a subject stands under
# several groups in the subjects' data (one group a subject: it goes on)
.group_count_line <- function(x, r, subj, msg) {
  keys <- .group_count_keys(x, r, subj)
  sd <- .r_name(.adata_subjects_of(x$analysis_data, .data_col(r)) %||% .data_col(r))
  cols <- .lay(.c_str(c(subj, keys)), width = Inf)
  sprintf("if (all(%s %%in%% names(%s)) && anyDuplicated(unique(%s[%s])[[%s]]) > 0L) stop(%s, call. = FALSE)",
          cols, sd, sd, cols, q(subj), q(msg))
}
