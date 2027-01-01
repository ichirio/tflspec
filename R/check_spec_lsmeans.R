# tfl_check_spec(adam = ): adjusted means on the study's data (SR1500,
# SR1501).  lsmeans_diff with more than two groups is an error, lsmeans
# with another factor in the model a warning that names it: what the program's
# own step says when it runs (the study helpers two_groups() and
# means_over()), said before the run.  Only where the data are known here:
# not of an item of condition rows, nor of a data row made by `code` or `then`.
.check_lsmeans_rows <- function(study, adam, ids, get_df = NULL) {
  if (is.null(adam) || isFALSE(adam) || is.null(study$dir)) return(.check_rows())
  x <- tryCatch(suppressMessages(suppressWarnings(.check_ard_spec(study))), error = function(e) NULL)
  if (is.null(x)) return(.check_rows())
  a <- .normalize_ard_sheet(x$analyses %||% data.frame(), "analyses")
  rows <- list(.check_rows())
  for (i in which(a$output_id %in% ids)) {
    r <- a[i, ]
    m <- .lsmeans_model(r)
    if (is.null(m) || !is.null(.item_conditions(r))) next
    ad <- .adata_of(.adata_sheet(x), r$output_id)
    df <- .lsmeans_data(x, ad, r, c(m$group, m$others, .subject_key(x)), get_df %||% .ne_na_reader(study, adam))
    if (is.null(df)) next
    said <- function(level, e) rows[[length(rows) + 1L]] <<- .check_rows(
      output_id = r$output_id, part = "ard", item = paste("analysis", r$analysis_id), level = level, message = conditionMessage(e))
    h <- .helpers_env()[[m$fn]]
    tryCatch(withCallingHandlers({
      if (m$fn == "two_groups") h(df, m$group, r$analysis_id, subject = m$subject) else {
        h(df, m$group, m$others, r$analysis_id)
        # (lsmeans gives means and no difference: said here alone, the run goes on, SR1522)
        if (!m$subject) .helpers_env()$means_apart(df, m$group, paste0(r$analysis_id, ": the model of the adjusted means"))
      }
    },
      warning = function(w) { said("warning", w); invokeRestart("muffleWarning") }), error = function(e) said("error", e))
  }
  do.call(rbind, rows)
}

# The records an analysis reads, with those of the variables `vars` the check
# knows (one the subjects' data have is taken from there); NULL when not known
.lsmeans_data <- function(x, ad, r, vars, get_df) {
  ds <- .n_rows_from(x, ad, r)
  if (is.na(ds) || is.null(get_df)) return(NULL)
  vars <- .n_known_vars(ad, r, vars, counts = FALSE)
  subj <- .subject_key(x)
  df <- get_df(ds)
  df <- if (!is.null(df)) .n_keep(df, .n_rows_where(x, ad, r, ds), id = r$output_id %||% NA_character_, at = paste("analysis", r$analysis_id %||% ""))
  df <- if (!is.null(df)) .n_keep_subjects(df, .n_subject_sets(x, ad, r, ds), subj, get_df)
  if (is.null(df) || !length(vars)) return(NULL)
  from <- if (!is.na(r$data %||% NA)) .n_add_dataset(x, ad, r$data) else NA
  sd <- if (!is.na(from)) get_df(from)
  for (v in setdiff(vars, names(df))) if (v %in% names(sd)) df[[v]] <- sd[[v]][match(df[[subj]], sd[[subj]])]
  df[intersect(vars, names(df))]
}
