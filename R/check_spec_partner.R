# The order of a column by its numeric partner (order_levels(): AVISIT by
# AVISITN, PARAM by PARAMN): used when the pair is one to one.  A partner with
# a missing number, a text with two numbers or a number with two texts is not
# used -- the values stay in today's order -- and the data check says which.
# Only for a column a report shows as columns or pages (its by and strata),
# not for every column of a dataset.
.check_partner_rows <- function(study, adam, ids, get_df = NULL) {
  if (is.null(adam) || isFALSE(adam) || is.null(study$dir) || !length(ids)) return(.check_rows())
  x <- tryCatch(suppressMessages(suppressWarnings(.check_ard_spec(study))),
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
      # (one value cannot stand in a wrong order: nothing to say; a best response's
      # "OVERALL" with no number is ordinary)
      if (length(unique(pr$x)) < 2L) next
      say <- if (anyNA(pr$n)) list("partner_none", NULL) else if (anyDuplicated(pr$x)) {
        list("partner_value", pr$x[anyDuplicated(pr$x)])
      } else if (anyDuplicated(pr$n)) {
        list("partner_number", format(pr$n[anyDuplicated(pr$n)]))
      }
      if (is.null(say)) next
      rows[[length(rows) + 1L]] <- .check_say(
        .check_sentences[[say[[1L]]]], c(d, v, p, say[[2L]], p),
        output_id = NA_character_, part = "ard", item = paste("data", d, v), level = "warning")
    }
  }
  do.call(rbind, rows)
}

# The column that holds a variable's numeric order: the study helpers say it
# (inst/helpers/study_helpers.R, .partner_name()), the one place
.partner_name <- function(v) .helpers_env()$.partner_name(v)
