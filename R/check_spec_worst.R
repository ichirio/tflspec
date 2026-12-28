# tfl_check_spec(adam = ): a level of the worst-level column (`worst_var`,
# AESEV, ATOXGR) that `worst_levels` does not name.  The run stops there
# (ard_hierarchical_worst() in inst/helpers/study_helpers.R, in the same
# words); this says it before the run, as an error, with the study's data
# read: the records the analysis keeps (its data's conditions and subjects).
# A level only in the records the analysis drops is no row.  The levels are
# compared as text (the grade 5 of a number and of a text are the same).
# Where the levels are not known here (neither `worst_levels` given nor a
# factor), or the data cannot be read: no row.

.check_worst_rows <- function(study, adam, ids, get_df = NULL) {
  if (is.null(adam) || isFALSE(adam) || is.null(study$dir)) return(.check_rows())
  x <- tryCatch(suppressMessages(suppressWarnings(.check_ard_spec(study))),
                error = function(e) NULL)
  if (is.null(x)) return(.check_rows())
  a <- .normalize_ard_sheet(x$analyses %||% data.frame(), "analyses")
  if (!nrow(a) || !"args" %in% names(a)) return(.check_rows())
  at <- which(a$output_id %in% ids & !is.na(a$args) & vapply(a$args, function(v) {
    "worst" %in% tryCatch(.args_given(v), error = function(e) character())
  }, NA))
  if (!length(at)) return(.check_rows())
  get_df <- get_df %||% .ne_na_reader(study, adam)
  if (is.null(get_df)) return(.check_rows())
  subj <- .subject_key(x)
  rows <- list(.check_rows())
  for (i in at) {
    g <- tryCatch(.args_list(a$args[i]), error = function(e) NULL)
    w <- if (!is.null(g)) tryCatch(all.vars(g$worst), error = function(e) character())
    if (length(w) != 1L) next
    levs <- tryCatch(as.character(eval(g$worst_levels, baseenv())), error = function(e) NULL)
    ad <- .adata_of(.adata_sheet(x), a$output_id[i])
    ds <- .n_rows_from(x, ad, a[i, ])
    df <- if (!is.na(ds)) get_df(ds)
    if (is.null(df)) next
    df <- .n_keep(df, .n_rows_where(x, ad, a[i, ], ds), id = a$output_id[i], at = paste("analysis", a$analysis_id[i]))
    if (is.null(df) || !w %in% names(df)) next
    df <- .n_keep_subjects(df, .n_subject_sets(x, ad, a[i, ], ds), subj, get_df)
    if (is.null(df)) next
    from_list <- !length(levs)
    if (from_list) {
      if (!is.factor(df[[w]])) next
      levs <- levels(df[[w]])
    }
    val <- as.character(df[[w]])
    val[!is.na(val) & !nzchar(trimws(val))] <- NA
    msg <- .worst_outside_text(w, levs, val, from_list)
    if (is.null(msg)) next
    rows[[length(rows) + 1L]] <- .check_rows(
      output_id = a$output_id[i], part = "ard", item = paste("analysis", a$analysis_id[i], "/ worst_levels"),
      level = "error", message = msg)
  }
  out <- do.call(rbind, rows)
  out[!duplicated(out), , drop = FALSE]
}

# The sentence for the values `val` of the column `w` that its levels `levs`
# lack, or NULL when there are none (the same words as the run's stop)
.worst_outside_text <- function(w, levs, val, from_list = FALSE) {
  odd <- sort(setdiff(unique(val[!is.na(val)]), levs))
  if (!length(odd)) return(NULL)
  n <- vapply(odd, function(o) sum(val == o, na.rm = TRUE), 0L)
  rec <- function(k) paste0(k, ifelse(k == 1L, " record", " records"))
  paste0("worst_var ", w, ": ",
         if (length(odd) == 1L) {
           paste0(rec(n), " ", if (n == 1L) "has" else "have", " the level ", odd, ", which is not in ")
         } else {
           paste0(rec(sum(n)), " have levels that are not in ")
         },
         if (from_list) "the code list's levels" else "worst_levels", " (", paste(levs, collapse = ", "), ")",
         if (length(odd) > 1L) paste0(": ", paste0(odd, " (", rec(n), ")", collapse = ", ")), "; ",
         if (from_list) "give worst_levels with " else "add ",
         if (length(odd) == 1L) "the level" else "the levels",
         if (from_list) " added" else " to worst_levels", ".")
}
