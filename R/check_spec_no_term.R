# tfl_check_spec(adam = ): records of a nested count (method hierarchical, t_hierarchy) that
# have no value of one of its variables, an adverse event not coded yet (SR1528): a warning
# with the number of records and subjects, the rows that count them and those that don't, and
# the way to show them.  Numbers only, no subject is named.  Only where the data are known
# here: not of an item of condition rows, nor of a data row made by `code` or `then`.
.check_no_term_rows <- function(study, adam, ids, get_df = NULL) {
  if (is.null(adam) || isFALSE(adam) || is.null(study$dir)) return(.check_rows())
  x <- tryCatch(suppressMessages(suppressWarnings(.check_ard_spec(study))), error = function(e) NULL)
  if (is.null(x)) return(.check_rows())
  a <- .normalize_ard_sheet(x$analyses %||% data.frame(), "analyses")
  subj <- .subject_key(x)
  get_df <- get_df %||% .ne_na_reader(study, adam)
  rows <- list(.check_rows())
  for (i in which(a$output_id %in% ids & a$method %in% c("hierarchical", "hierarchical_count"))) {
    r <- a[i, ]
    vars <- .split_bar(r$variables)
    if (!length(vars) || !is.null(.item_conditions(r))) next
    ad <- .adata_of(.adata_sheet(x), r$output_id)
    df <- .lsmeans_data(x, ad, r, c(vars, subj), get_df)
    if (is.null(df) || !all(c(vars, subj) %in% names(df))) next
    lack <- vapply(df[vars], function(v) is.na(v) | !nzchar(trimws(as.character(v))), logical(nrow(df)))
    lack <- matrix(lack, ncol = length(vars), dimnames = list(NULL, vars))
    lack[, .no_term_named(ad, r, vars)] <- FALSE
    said <- .no_term_text(lack, as.character(df[[subj]]), vars, r)
    rows <- c(rows, lapply(said, function(m) .check_rows(
      output_id = r$output_id, part = "ard", item = paste("analysis", r$analysis_id), level = "warning", message = m)))
  }
  out <- do.call(rbind, rows)
  # (the same count is made twice in a report with a risk difference)
  out[!duplicated(out[c("output_id", "message")]), , drop = FALSE]
}

# Those of `vars` whose missing values the report's data steps give a level: missing_level()
.no_term_named <- function(ad, r, vars) {
  d <- r$data %||% NA
  ch <- if (!is.na(d)) .adata_chain(ad, d)
  dv <- c(as.character(ad$derive[match(ch, ad$data_id)]), as.character(r$derive %||% NA))
  dv <- unlist(lapply(dv[!is.na(dv)], .split_bar))
  hit <- regmatches(dv, regexec("^\\s*([A-Za-z.][A-Za-z0-9._]*)\\s*=\\s*(post_)?missing_level\\(", dv))
  intersect(vars, vapply(hit, function(h) if (length(h)) h[[2L]] else "", ""))
}

# A sentence for each set of missing variables: `lack` TRUE where a record (a row) lacks a
# variable (a column), `id` the records' subjects
.no_term_text <- function(lack, id, vars, r) {
  g <- tryCatch(.args_list(r$args), error = function(e) NULL)
  first <- identical(r$method, "hierarchical") && isTRUE(g$over_variables)
  worst <- "worst" %in% names(g)
  list_ <- function(v) if (length(v) < 2L) v else paste(paste(v[-length(v)], collapse = ", "), "and", v[length(v)])
  key <- apply(lack, 1L, function(l) paste(vars[l], collapse = "|"))
  lapply(setdiff(unique(key[order(match(key, vars))]), ""), function(k) {
    at <- key == k
    miss <- strsplit(k, "|", fixed = TRUE)[[1L]]
    n <- c(sum(at), length(unique(id[at])))
    # (a count of the worst level reads each variable's rows by itself: those before the
    # first missing one count the record; the plain count leaves the record out of all)
    ok <- if (worst) vars[seq_len(match(miss[[1L]], vars) - 1L)]
    counts <- c(if (first) "the first row (any event)", if (length(ok)) paste("the rows of", list_(ok)))
    have <- setdiff(vars, miss)
    sprintf("%d record%s of %d subject%s %s no %s%s.  %s %s.  To show %s, give the missing value a level of its own in the data row%s: derive: '%s'",
            n[1L], if (n[1L] == 1L) "" else "s", n[2L], if (n[2L] == 1L) "" else "s", if (n[1L] == 1L) "has" else "have", list_(miss),
            if (length(have)) sprintf(" (%s %s there)", list_(have), if (length(have) == 1L) "is" else "are") else "",
            if (n[1L] == 1L) "It is" else "They are",
            if (length(counts)) {
              sprintf("counted in %s, not in the rows of %s", paste(counts, collapse = " and "), list_(setdiff(vars, ok)))
            } else "in no row of the table", if (n[1L] == 1L) "it" else "them", if (is.na(r$data %||% NA)) "" else paste0(" ", r$data),
            paste(sprintf("%s = missing_level(%s, \"Uncoded\")", miss, miss), collapse = " | "))
  })
}
