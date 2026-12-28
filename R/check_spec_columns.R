# ============================================================================
#  tfl_check_spec(): the datasets and columns an analysis names, against the
#  study's data
# ============================================================================
#
#  Each analysis's `by` and `variables` are columns of the data it reads.
#  Looked at where the columns are known here (the datasets read from the
#  study's data, with the columns the report's rows make: .sby_columns()).  A
#  row says the report, the analysis and the name, and the nearest name there
#  is; never a value of the data.

# (is a message, or its part after a "<report> / <item>: ", in the rows the
# check has already?)
.said_already <- function(m, said) {
  at <- c(1L, gregexpr(": ", m, fixed = TRUE)[[1L]] + 2L)
  tails <- substring(m, at[at > 0L])
  any(vapply(tails[nchar(tails) >= 25L], function(z) any(grepl(z, said, fixed = TRUE)), NA))
}

# `said`: the messages of the check's rows so far, none said twice
.check_columns_rows <- function(study, adam, ids, get_df = NULL, said = character()) {
  if (is.null(adam) || isFALSE(adam) || is.null(study$dir) || !length(ids)) return(.check_rows())
  # (a definition that cannot be made -- a `from` that is no dataset, a
  # population that is none: its message, the report named in it)
  err <- NULL
  x <- tryCatch(suppressMessages(suppressWarnings(.check_ard_spec(study))),
                error = function(e) { err <<- e; NULL })
  if (is.null(x)) {
    if (inherits(err, "tflspec_ard_spec_error")) {
      m <- strsplit(conditionMessage(err), "\n", fixed = TRUE)[[1L]]
      m <- trimws(m[nzchar(trimws(m)) & !grepl("^The ARD definition is not valid", m)])
      m <- m[!vapply(m, .said_already, NA, said = said)]
      if (!length(m)) return(.check_rows())
      return(.check_rows(NA_character_, "ard", "analysis_data", "error", m))
    }
    return(.check_rows())
  }
  ad <- .adata_sheet(x)
  an <- x$analyses
  rows <- list(.check_rows())
  say <- function(o, item, msg) rows[[length(rows) + 1L]] <<- .check_rows(
    output_id = o, part = "ard", item = item, level = "error", message = msg)
  near_text <- function(name, known) {
    n <- .near_name(name, known)
    if (is.na(n)) "" else sprintf(" Did you mean `%s`?", n)
  }
  if (is.null(an) || !nrow(an)) return(do.call(rbind, rows))
  get_df <- get_df %||% .ne_na_reader(study, adam)
  if (is.null(get_df)) return(do.call(rbind, rows))
  name_re <- "^[A-Za-z][A-Za-z0-9_.]*$"
  # (a count of subjects: its `variables` is the name of the row it makes)
  keys <- tfl_ard_methods()
  names_row <- function(method) {
    k <- .method_key(method, keys)
    !is.na(k) && identical(.method_form(keys, k, keys$call[k]), "subjects")
  }
  for (i in which(an$output_id %in% ids)) {
    if (!is.na(an$code[i] %||% NA) || isTRUE(.ard_yes(an$optional[i] %||% NA))) next
    src <- an$data[i]
    if (is.na(src)) src <- an$dataset[i]
    if (is.na(src)) next
    cols <- .sby_columns(x, .adata_of(ad, an$output_id[i]), src, get_df)
    if (is.null(cols)) next
    cols <- c(cols, .derive_names(an$derive[i] %||% NA))
    for (field in c("by", if (!names_row(an$method[i])) "variables")) {
      for (v in .split_bar(an[[field]][i])) {
        if (!grepl(name_re, v) || v %in% cols) next
        say(an$output_id[i], paste("analysis", an$analysis_id[i]), sprintf(
          "%s: analysis %s: `%s` %s is not a column of %s.%s",
          an$output_id[i], an$analysis_id[i], field, v, src, near_text(v, cols)))
      }
    }
  }
  do.call(rbind, rows)
}
