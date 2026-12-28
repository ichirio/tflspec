# tfl_check_spec(adam = ): an analysis whose n is a count of subjects, with a
# subject counted more than once in one of its groups (SR1212-SR1214).  For
# any group (by, strata, per), not one variable: after the data row's steps
# the check runs here (the conditions, a plain `derive` and `distinct`),
# the rows of each group are compared with the subjects they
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
  x <- tryCatch(suppressMessages(suppressWarnings(.check_ard_spec(study))),
                error = function(e) NULL)
  if (is.null(x)) return(.check_rows())
  a <- .normalize_ard_sheet(x$analyses %||% data.frame(), "analyses")
  if (!nrow(a)) return(.check_rows())
  keys <- tfl_ard_methods()
  meth <- vapply(a$method %||% rep(NA_character_, nrow(a)), function(m) {
    k <- .method_key(m, keys)
    if (is.na(k)) NA_character_ else keys$method[k]
  }, "")
  # (not BIGN on a data row: it counts each subject once, .bign_once())
  todo <- which(a$output_id %in% ids & meth %in% .nsub_methods &
                  !(a$analysis_id %in% .bign_id & !is.na(.data_col(a))))
  if (!length(todo)) return(.check_rows())
  get_df <- get_df %||% .ne_na_reader(study, adam)
  if (is.null(get_df)) return(.check_rows())
  subj <- .subject_key(x)
  ards <- as.data.frame(x$ards %||% data.frame())
  rows <- list(.check_rows())
  for (i in todo) {
    r <- a[i, , drop = FALSE]
    # (its own R makes the rows: how many a subject has is not known, and the
    # denominator is one of records)
    m <- .nsub_unknown(x, r, subj)
    if (!is.null(m)) {
      rows[[length(rows) + 1L]] <- .check_rows(
        output_id = r$output_id, part = "ard", item = paste("analysis", r$analysis_id),
        level = "warning", message = m)
      next
    }
    df <- tryCatch(.nsub_rows(x, r, subj, get_df), error = function(e) NULL)
    if (is.null(df)) next
    g <- .nsub_groups(r, ards)
    # (BIGN's groups are its variables: a subject of two treatments is one in each)
    if (r$analysis_id %in% .bign_id) g <- unique(c(g, .split_bar(r$variables)))
    if (!all(g %in% names(df))) next
    vars <- .split_bar(r$variables)
    vars <- vars[!is.na(vars) & vars %in% names(df)]
    # (a summary's n is of each variable's values; a count's, of the rows)
    sets <- if (meth[i] %in% .nsub_continuous && length(vars)) {
      lapply(vars, function(v) df[!is.na(df[[v]]), , drop = FALSE])
    } else list(df)
    m <- .nsub_message(sets, g, subj)
    if (!is.null(m)) {
      # (records over subjects: the number stays as asked, and is said)
      ad <- .adata_of(.adata_sheet(x), r$output_id)
      den <- r$denominator %||% NA
      if (den %in% ad$data_id && .adata_one_row(ad, den, subj, g)) {
        m <- paste0(m, sprintf(paste0(" Its denominator, %s, has one row a subject: the percentage is of records ",
                                      "over subjects (`method: subjects` counts the subjects)."), den))
      }
      rows[[length(rows) + 1L]] <- .check_rows(
        output_id = r$output_id, part = "ard", item = paste("analysis", r$analysis_id),
        level = "warning", message = m)
    }
  }
  out <- do.call(rbind, rows)
  out[!duplicated(out), , drop = FALSE]
}

# What is said of an analysis on a row made by its own R (`code:`) over a denominator
# that is not one row a subject; NULL for any other
.nsub_unknown <- function(x, r, subj) {
  ad <- .adata_of(.adata_sheet(x), r$output_id)
  d <- .data_col(r)
  den <- r$denominator %||% NA
  if (is.na(d) || !den %in% ad$data_id || identical(d, den)) return(NULL)
  code <- ad$code[match(.adata_chain(ad, d), ad$data_id)] %||% NA
  if (all(is.na(code)) || .adata_one_row(ad, den, subj, c(.split_bar(r$by), .split_bar(r$strata %||% NA)))) return(NULL)
  sprintf(paste0("the rows of %s are made by its own R and are counted as records, over the records of its denominator, %s. ",
                 "To count subjects on both sides write `method: subjects`."), d, den)
}

# An analysis's group variables: the groups of its ards (their `by`) and its
# own by, strata and per.  A variable some call counts the cells of
# (`variables`: a shift table's category after baseline) is not a group a
# subject's records are told apart by, unless the analysis itself groups by it:
# two records of a subject in one block of the table are two records in a group,
# whichever cell each of them is in.
.nsub_groups <- function(r, ards) {
  own <- unlist(lapply(c(r$by, r$strata %||% NA, r$analysis_per %||% NA), .split_bar))
  k <- if (nrow(ards) && all(c("output_id", "analysis_id", "by") %in% names(ards))) {
    which(ards$output_id %in% r$output_id & ards$analysis_id %in% r$analysis_id)
  }
  g <- if (length(k)) {
    cells <- if ("variables" %in% names(ards)) unlist(lapply(ards$variables[k], .split_bar))
    c(setdiff(trimws(unlist(lapply(ards$by[k], .split_bar))), trimws(cells)), own)
  } else own
  g <- trimws(g)
  unique(g[!is.na(g) & nzchar(g)])
}

# The rows an analysis counts, as its program makes them: its dataset (with
# the datasets sheet's derive), the subjects it is joined to, its
# population's condition and derive (of the same dataset), each analysis
# data row's condition, derive and distinct, its own condition and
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
    # (a `then` that is only dplyr::mutate() changes columns, not who has how
    # many records: not run here, not a reason to say nothing; so are the
    # helpers of .nsub_passes)
    th <- .nsub_then(cell(row, "then"))
    if (length(cell(row, "code")) || is.null(th)) return(NULL)
    df <- .nsub_add(df, x, ad, id, unlist(lapply(cell(row, "add"), .split_bar)), subj, get_df)
    if (is.null(df)) return(NULL)
    df <- .nsub_derive(.n_keep(df, cell(row, "where")), cell(row, "derive"))
    if (is.null(df)) return(NULL)
    # (`distinct` before `arrange`, tflspec#1383 F: the first row of the
    # data's own order; the order does not change who is counted)
    dis <- unlist(lapply(cell(row, "distinct"), .split_bar))
    if (length(dis)) {
      if (!all(dis %in% names(df))) return(NULL)
      df <- df[!duplicated(df[dis]), , drop = FALSE]
    }
    # (a record with no group is left out: drop_no_group())
    for (g in th) {
      if (!all(g %in% names(df))) return(NULL)
      df <- df[Reduce(`&`, lapply(df[g], function(v) !is.na(v) & nzchar(as.character(v)))), , drop = FALSE]
    }
  }
  if (is.null(df)) return(NULL)
  .nsub_derive(.n_keep(df, cell(r, "where")), cell(r, "derive"))
}

# `df` with the columns a row's `add` takes from the subjects (the data its
# subjects are kept by, else its analysis set's: .n_add_dataset()), by the
# subject key; NULL when they are not there to take
.nsub_add <- function(df, x, ad, id, cols, subj, get_df) {
  cols <- setdiff(cols[!is.na(cols) & nzchar(cols)], names(df))
  if (!length(cols)) return(df)
  ds <- .n_add_dataset(x, ad, id)
  sd <- if (!is.na(ds)) get_df(ds)
  if (is.null(sd) || !all(c(subj, cols) %in% names(sd))) return(NULL)
  at <- match(df[[subj]], sd[[subj]])
  for (v in cols) df[[v]] <- sd[[v]][at]
  df
}

# `df` with the columns a derive makes (`NAME = expression | ...`, each in
# turn); NULL when one is not of that form or does not evaluate to a column
.nsub_derive <- function(df, derive) {
  if (is.null(df)) return(NULL)
  for (piece in unlist(lapply(derive[!is.na(derive)], .split_bar))) {
    # (a missing value as a level of its own changes no value that is counted)
    if (grepl("^\\s*[A-Za-z.][A-Za-z0-9._]*\\s*=\\s*(post_)?missing_level\\(", piece)) next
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

# The study helpers a `then` may have that leave the records as they are, or stop;
# TRUE for one that leaves out the records with no value of the variables it names
# (its last argument)
.nsub_passes <- c(drop_no_group = TRUE, one_value_each = FALSE, one_record_each = FALSE, tfl_check_one_record = FALSE)

# A data row's `then`: the variables of each drop_no_group() in it, a list
# (empty for steps that leave every record: dplyr::mutate() and the others of .nsub_passes);
# NULL when a step is any other
.nsub_then <- function(then) {
  out <- list()
  for (code in then) {
    if (.only_mutate(code)) next
    e <- tryCatch(str2lang(code), error = function(err) NULL)
    if (is.null(e)) return(NULL)
    while (is.call(e)) {
      fn <- paste(deparse(e[[1L]]), collapse = "")
      a <- as.list(e)[-1L]
      # (`x |> f(...)` reads as f(x, ...): the step before is the first argument)
      before <- if (length(a) && is.call(a[[1L]]) && !nzchar((names(a) %||% "")[1L]) &&
                      !identical(a[[1L]][[1L]], as.name("c"))) a[[1L]]
      if (!fn %in% names(.nsub_passes)) return(NULL)
      if (.nsub_passes[[fn]]) {
        g <- tryCatch(eval(a[[length(a)]], baseenv()), error = function(err) NULL)
        if (!is.character(g)) return(NULL)
        out <- c(out, list(g))
      }
      e <- before
    }
    if (is.null(e) || is.name(e)) next
    return(NULL)
  }
  out
}

# Is a step of a row's own R one call of dplyr::mutate() and nothing more
# (`mutate(...) |> filter(...)` is a call of filter())?
.only_mutate <- function(code) {
  e <- tryCatch(str2lang(code), error = function(err) NULL)
  # (`x |> distinct(...) |> mutate(...)` reads as mutate(distinct(x, ...), ...):
  # what comes before is its first argument, with no name)
  is.call(e) && paste(deparse(e[[1L]]), collapse = "") %in% c("dplyr::mutate", "mutate") &&
    !is.null(names(e)) && all(nzchar(names(e)[-1L]))
}
