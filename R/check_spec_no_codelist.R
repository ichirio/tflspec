# ============================================================================
#  tfl_check_spec(): a variable a report uses that the study has no code list of
# ============================================================================
#
#  Spec 2-3-10.  A categorical variable (an analysis's `by` or a categorical
#  analysis's `variables`) with no code list is put in order by the program
#  without one (order_levels() in study_helpers.R): by its numeric pair (SEXN
#  for SEX) when the data has it, else as the ARD sorts text (byte order); and
#  a level the analysis set has no record of is not made a level, so it does
#  not appear.  The note is for the text variables with no number variable: a
#  pair decides their order in the data, in the study's own hands.  That is said
#  once for a report, naming its variables, as a note.  Not said of: a variable with a list (the study's, the series', the
#  report's own, the define's through adam_meta), a number or a date, a column
#  that is a factor in the data (its levels decide), a continuous analysis's
#  variable.

# The dataset a report's data row `id` is made from, through its `from`s
.ncl_dataset <- function(ad, id, seen = character()) {
  if (is.na(id) || id %in% seen) return(NA_character_)
  if (!id %in% ad$data_id) return(id)
  .ncl_dataset(ad, ad$from[match(id, ad$data_id)], c(seen, id))
}

# The variables the define (adam_meta) gives a list: its dataset's columns
.ncl_define_vars <- function(study) {
  v <- study$adam_meta$variables
  if (!is.data.frame(v) || !nrow(v)) return(character())
  has <- !is.na(v$codelist %||% NA) & nzchar(as.character(v$codelist %||% ""))
  unique(as.character(v$variable[has]))
}

# The check's rows: one note a report naming its variables with no list
.check_no_codelist_rows <- function(study, adam, ids, outs, get_df = NULL) {
  if (is.null(adam) || isFALSE(adam) || is.null(study$dir) || !length(ids)) return(.check_rows())
  x <- tryCatch(suppressMessages(suppressWarnings(.ard_spec_of_study(study, any_record = FALSE)$spec)),
                error = function(e) NULL)
  an <- x$analyses
  if (is.null(an) || !nrow(an)) return(.check_rows())
  get_df <- get_df %||% .ne_na_reader(study, adam)
  if (is.null(get_df)) return(.check_rows())
  ad <- .adata_sheet(x)
  keys <- tfl_ard_methods()
  kind <- vapply(an$method, function(m) {
    k <- .method_key(m, keys)
    if (is.na(k)) "" else keys$kind[k]
  }, "")
  defined <- .ncl_define_vars(study)
  rows <- list(.check_rows())
  all_vars <- character()
  for (id in intersect(ids, unique(an$output_id))) {
    a <- an[an$output_id %in% id, , drop = FALSE]
    have <- c(names(study$codelists), names(outs[[id]]$codelists))
    ad_o <- .adata_of(ad, id)
    used <- character()
    listless <- character()
    for (i in seq_len(nrow(a))) {
      if (!is.na(a$code[i] %||% NA)) next
      vars <- c(.split_bar(a$by[i]), if (identical(kind[an$output_id %in% id][i], "categorical")) .split_bar(a$variables[i]))
      vars <- setdiff(vars, c(have, defined))
      if (!length(vars)) next
      src <- a$data[i]
      if (is.na(src)) src <- a$dataset[i]
      df <- tryCatch(get_df(.ncl_dataset(ad_o, src)), error = function(e) NULL)
      for (v in vars) {
        col <- if (is.data.frame(df) && v %in% names(df)) df[[v]]
        # (a number, a date or a factor: its own order and levels decide)
        if (!is.null(col) && !is.character(col)) next
        # (its number variable decides the order, order_levels(): SEX by SEXN)
        listless <- c(listless, v)
        pair <- if (is.data.frame(df)) df[[.partner_name(v)]]
        if (is.numeric(pair)) next
        used <- c(used, v)
      }
    }
    all_vars <- unique(c(all_vars, listless))
    used <- unique(used)
    if (!length(used)) next
    rows[[length(rows) + 1L]] <- .check_rows(
      output_id = id, part = "codelists", item = paste(used, collapse = ", "), level = "note",
      message = sprintf(paste0(
        "report %s: the study has no code list of %s. The order of %s is not set by a code list: ",
        "the values are sorted as text, and the data has no number variable of it (such as SEXN for SEX). ",
        "Add a code list in spec/defaults.yml codelists: (or the report's codelists:) to set the order."),
        id, paste(used, collapse = ", "), if (length(used) > 1L) "their values" else "its values"))
  }
  # (once for the study: a value nobody has does not appear, whatever decides the order)
  if (length(all_vars)) {
    rows[[length(rows) + 1L]] <- .check_rows(
      output_id = NA_character_, part = "study", item = paste0("codelists: ", paste(all_vars, collapse = ", ")),
      level = "note",
      message = sprintf(paste0(
        "No code list for %s: a value nobody has does not appear in the tables and figures. ",
        "Write the list in spec/defaults.yml codelists: to have the value with 0 subjects."),
        paste(all_vars, collapse = ", ")))
  }
  do.call(rbind, rows)
}
