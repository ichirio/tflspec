# The order of a column by its numeric partner (order_levels(): AVISIT by
# AVISITN, PARAM by PARAMN): used when the pair is one to one.  A partner with
# a missing number, a text with two numbers or a number with two texts is not
# used -- the values stay in today's order -- and the data check says which.
# Only for a column a report shows as columns or pages (its by and strata),
# not for every column of a dataset.
.check_partner_rows <- function(study, adam, ids, get_df = NULL) {
  if (is.null(adam) || isFALSE(adam) || is.null(study$dir) || !length(ids)) return(.check_rows())
  x <- tryCatch(suppressMessages(suppressWarnings(.ard_spec_of_study(study, any_record = FALSE)$spec)),
                error = function(e) NULL)
  if (is.null(x)) return(.check_rows())
  a <- x$analyses[x$analyses$output_id %in% ids, , drop = FALSE]
  ad <- .adata_of(.adata_sheet(x), ids)
  ds <- unique(stats::na.omit(c(a$dataset, x$populations$dataset, ad$from[ad$from %in% x$datasets$dataset])))
  a <- tryCatch(.item_attach(x, a), error = function(e) a)
  used <- unique(unlist(lapply(seq_len(nrow(a)), function(i) .row_order_vars(a[i, , drop = FALSE]))))
  get_df <- get_df %||% .ne_na_reader(study, adam)
  if (is.null(get_df)) return(.check_rows())
  rows <- list(.check_rows())
  for (d in ds) {
    df <- tryCatch(get_df(d), error = function(e) NULL)
    if (!is.data.frame(df)) next
    for (v in intersect(names(df), used)) {
      p <- .partner_name(v)
      if (!is.character(df[[v]]) || !is.numeric(df[[p]]) || grepl("^(TRT|ARM|ACTARM)", v)) next
      t <- df[[v]]
      t[!is.na(t) & !nzchar(trimws(t))] <- NA
      pr <- unique(data.frame(x = t[!is.na(t)], n = df[[p]][!is.na(t)], stringsAsFactors = FALSE))
      why <- if (anyNA(pr$n)) "a value has no number" else if (anyDuplicated(pr$x)) {
        sprintf("`%s` has more than one number", pr$x[anyDuplicated(pr$x)])
      } else if (anyDuplicated(pr$n)) {
        sprintf("the number %s is of more than one value", format(pr$n[anyDuplicated(pr$n)]))
      }
      if (is.null(why)) next
      rows[[length(rows) + 1L]] <- .check_rows(
        output_id = NA_character_, part = "ard", item = paste("data", d, v), level = "warning",
        message = sprintf(paste("%s: %s has %s as its numeric partner, but they are not one to one (%s):",
                                "the values stay in the order they are in, not in %s's"), d, v, p, why, p))
    }
  }
  do.call(rbind, rows)
}

# The column that holds a variable's numeric order: the study helpers say it
# (inst/helpers/study_helpers.R, .partner_name()), the one place
.partner_name <- function(v) {
  e <- .partner_env$e
  if (is.null(e)) {
    e <- new.env()
    sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = e)
    .partner_env$e <- e
  }
  e$.partner_name(v)
}
.partner_env <- new.env()
