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
  x <- tryCatch(suppressMessages(suppressWarnings(.ard_spec_of_study(study, any_record = FALSE)$spec)),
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
