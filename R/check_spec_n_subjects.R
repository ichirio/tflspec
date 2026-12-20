# tfl_check_spec(adam = ): an analysis whose n is a count of subjects, with a
# subject counted more than once in one of its groups (SR1212-SR1214).  For
# any group (by, strata, per), not one variable: after the data row's steps
# the check runs here (the conditions, a plain `derive`, `arrange` and
# `distinct`), the rows of each group are compared with the subjects they
# are of.  A data check, with the study's data as the `!=` check reads them
# (.ne_na_reader()): a warning, nothing rewritten.  The message says what
# was found and where to look; it does not name a fix, as the check cannot
# know which of the places is wrong (SR1213).  Not looked at (SR1214): an
# analysis counting records or events (its method), data with no subject
# variable, and a step that cannot be run here (`then`, `code`, condition
# rows, a derive or a condition that does not evaluate) -- nothing is said.

# The methods whose n is a count of subjects with one record each: those
# that count by the subject themselves (hierarchical, max, subjects,
# total_n), the records' and the events' (records, hierarchical_count,
# incidence_rate), the tests and the models are not.
.nsub_methods <- c("continuous", "categorical", "dichotomous", "missing", "mean_ci",
                   "proportion_ci")
.nsub_continuous <- c("continuous", "mean_ci")

# The warnings of the reports `ids`.  `adam` as .check_ne_na_rows() takes
# it; `get_df` its reader when the other data checks share one
.check_n_subject_rows <- function(study, adam, ids, get_df = NULL) {
  if (is.null(adam) || isFALSE(adam) || is.null(study$dir) || !length(ids)) return(.check_rows())
  x <- tryCatch(suppressMessages(suppressWarnings(.ard_spec_of_study(study, any_record = FALSE)$spec)),
                error = function(e) NULL)
  if (is.null(x)) return(.check_rows())
  a <- .normalize_ard_sheet(x$analyses %||% data.frame(), "analyses")
  if (!nrow(a)) return(.check_rows())
  keys <- tfl_ard_methods()
  meth <- vapply(a$method %||% rep(NA_character_, nrow(a)), function(m) {
    k <- .method_key(m, keys)
    if (is.na(k)) NA_character_ else keys$method[k]
  }, "")
  todo <- which(a$output_id %in% ids & meth %in% .nsub_methods)
  if (!length(todo)) return(.check_rows())
  get_df <- get_df %||% .ne_na_reader(study, adam)
  if (is.null(get_df)) return(.check_rows())
  subj <- .subject_key(x)
  ards <- as.data.frame(x$ards %||% data.frame())
  rows <- list(.check_rows())
  for (i in todo) {
    r <- a[i, , drop = FALSE]
    df <- tryCatch(.nsub_rows(x, r, subj, get_df), error = function(e) NULL)
    if (is.null(df)) next
    g <- .nsub_groups(r, ards)
    if (!all(g %in% names(df))) next
    vars <- .split_bar(r$variables)
    vars <- vars[!is.na(vars) & vars %in% names(df)]
    # (a summary's n is of each variable's values; a count's, of the rows)
    sets <- if (meth[i] %in% .nsub_continuous && length(vars)) {
      lapply(vars, function(v) df[!is.na(df[[v]]), , drop = FALSE])
    } else list(df)
    m <- .nsub_message(sets, g, subj)
    if (!is.null(m)) {
      rows[[length(rows) + 1L]] <- .check_rows(
        output_id = r$output_id, part = "ard", item = paste("analysis", r$analysis_id),
        level = "warning", message = m)
    }
  }
  out <- do.call(rbind, rows)
  out[!duplicated(out), , drop = FALSE]
}

# An analysis's group variables: its ARD's `by` when the ards sheet has it,
# else its by, strata and per
.nsub_groups <- function(r, ards) {
  k <- if (nrow(ards) && all(c("output_id", "analysis_id", "by") %in% names(ards))) {
    which(ards$output_id %in% r$output_id & ards$analysis_id %in% r$analysis_id)
  }
  g <- if (length(k)) unlist(lapply(ards$by[k], .split_bar)) else
    unlist(lapply(c(r$by, r$strata %||% NA, r$analysis_per %||% NA), .split_bar))
  g <- trimws(g)
  unique(g[!is.na(g) & nzchar(g)])
}

# The rows an analysis counts, as its program makes them: its dataset (with
# the datasets sheet's derive), the subjects it is joined to, its
# population's condition and derive (of the same dataset), each analysis
# data row's condition, derive, arrange and distinct, its own condition and
# derive.  NULL when a step cannot be run here
.nsub_rows <- function(x, r, subj, get_df) {
  if (!is.null(.item_conditions(r))) return(NULL)
  if (!is.na(r$code %||% NA)) return(NULL)
  ad <- .adata_of(.adata_sheet(x), r$output_id)
  ds <- .n_rows_from(x, ad, r)
  if (is.na(ds)) return(NULL)
  df <- get_df(ds)
  if (is.null(df) || !subj %in% names(df)) return(NULL)
  dsd <- x$datasets$derive[match(toupper(ds), toupper(x$datasets$dataset))] %||% NA
  df <- .nsub_derive(df, dsd)
  if (is.null(df)) return(NULL)
  df <- .n_keep_subjects(df, .n_subject_sets(x, ad, r, ds), subj, get_df)
  d <- r$data %||% NA
  ch <- if (!is.na(d)) .adata_chain(ad, d)
  if (!is.na(d) && is.null(ch)) return(NULL)
  p <- if (!is.na(d)) .adata_pop(ad, d) else r$population_id %||% NA
  k <- match(p, x$populations$population_id)
  if (!is.null(df) && !is.na(k) && identical(toupper(x$populations$dataset[k]), toupper(ds))) {
    df <- .nsub_derive(.n_keep(df, stats::na.omit(x$populations$where[k])),
                       x$populations$derive[k] %||% NA)
  }
  cell <- function(row, key) {
    v <- if (key %in% names(row)) as.character(row[[key]]) else NA_character_
    v[!is.na(v) & nzchar(trimws(v))]
  }
  for (id in ch) {
    if (is.null(df)) return(NULL)
    row <- ad[match(id, ad$data_id), , drop = FALSE]
    if (length(c(cell(row, "code"), cell(row, "then")))) return(NULL)
    df <- .nsub_derive(.n_keep(df, cell(row, "where")), cell(row, "derive"))
    if (is.null(df)) return(NULL)
    arr <- unlist(lapply(cell(row, "arrange"), .split_bar))
    dis <- unlist(lapply(cell(row, "distinct"), .split_bar))
    if (length(dis)) {
      if (!all(dis %in% names(df))) return(NULL)
      ord <- .nsub_order(df, arr)
      if (is.null(ord)) return(NULL)
      df <- df[ord, , drop = FALSE]
      df <- df[!duplicated(df[dis]), , drop = FALSE]
    }
  }
  if (is.null(df)) return(NULL)
  .nsub_derive(.n_keep(df, cell(r, "where")), cell(r, "derive"))
}

# The rows' order of an `arrange` (columns, -column, desc(column)); NULL
# when one is not a column of `df`
.nsub_order <- function(df, arr) {
  if (!length(arr)) return(seq_len(nrow(df)))
  keys <- lapply(arr, function(t) {
    t <- trimws(t)
    desc <- grepl("^-|^desc[(]", t)
    v <- gsub("^-|^desc[(]|[)]$", "", t)
    if (!v %in% names(df)) return(NULL)
    z <- xtfrm(df[[v]])
    if (desc) -z else z
  })
  if (any(vapply(keys, is.null, TRUE))) return(NULL)
  do.call(order, unname(keys))
}

# `df` with the columns a derive makes (`NAME = expression | ...`, each in
# turn); NULL when one is not of that form or does not evaluate to a column
.nsub_derive <- function(df, derive) {
  if (is.null(df)) return(NULL)
  for (piece in unlist(lapply(derive[!is.na(derive)], .split_bar))) {
    if (!grepl("^\\s*[A-Za-z.][A-Za-z0-9._]*\\s*=[^=]", piece)) return(NULL)
    nm <- trimws(sub("=.*$", "", piece))
    e <- tryCatch(parse(text = sub("^[^=]*=", "", piece), keep.source = FALSE),
                  error = function(err) NULL)
    if (length(e) != 1L) return(NULL)
    v <- tryCatch(eval(e[[1L]], df, baseenv()), error = function(err) NULL)
    if (length(v) == 1L) v <- rep(v, nrow(df))
    if (is.null(v) || length(v) != nrow(df) || !is.atomic(v)) return(NULL)
    df[[nm]] <- v
  }
  df
}

# The message of the groups where a subject has more than one record (the
# sets: one, or a summary's one for each variable), or NULL when none.  The
# example: the group with the most records over its subjects, the first in
# the groups' order (and the sets') on a tie
.nsub_message <- function(sets, g, subj) {
  hit <- 0L
  tot <- 0L
  ex <- NULL
  most <- 0L
  for (s in sets) {
    if (!nrow(s)) next
    key <- if (length(g)) {
      do.call(paste, c(lapply(s[g], as.character), sep = "\r"))
    } else rep("", nrow(s))
    nrec <- tapply(s[[subj]], key, length)
    nsub <- tapply(s[[subj]], key, function(z) length(unique(z)))
    extra <- nrec - nsub
    tot <- max(tot, length(nrec))
    hit <- max(hit, sum(extra > 0L))
    b <- which.max(extra)
    if (length(b) && extra[[b]] > most) {
      most <- extra[[b]]
      where <- if (length(g)) {
        vals <- strsplit(names(nrec)[b], "\r", fixed = TRUE)[[1L]]
        length(vals) <- length(g)
        paste0(paste(paste0(g, "=", vals), collapse = ", "), " has ")
      } else "the analysis's rows have "
      ex <- sprintf("%s%d records of %d subjects", where, nrec[[b]], nsub[[b]])
    }
  }
  if (!hit) return(NULL)
  sprintf(paste0(
    "n counts records, not subjects, in %d of %d group%s: e.g. %s (subject: %s; groups: %s). ",
    "Check the subject variable, the group variables, the data row's where, and duplicates ",
    "in the data."), hit, tot, if (tot == 1L) "" else "s", ex, subj,
    if (length(g)) paste(g, collapse = ", ") else "none")
}
