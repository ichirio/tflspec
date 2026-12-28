# tfl_check_spec(adam = ): a table's header N and its counts, read from
# different data, where a column (or page) variable has another value for
# the same subject (A2, 2026-11-25).  The N is the report's own: whatever
# data or population its BIGN analysis names (ADSL's subjects, or the
# subjects with records in ADPC); the counts are its analyses that group by
# BIGN's variable.  Where the two data differ, a subject may be counted under
# one group in the N and under another in the rows.  A data check, with the
# study's data as the `!=` check reads them (.ne_na_reader()): a warning,
# nothing rewritten; values the program makes or reduces (.n_known_vars()):
# not compared.  Only an N the header shows (.bign_shown(), in
# R/check_spec_header_n.R); the rows
# compared are those the ARD program counts (the subjects it joins them to,
# .n_subject_sets()); a condition that cannot be run here: no row.

# The dataset an analysis's rows come from (a row of the analyses sheet; `ad`
# its report's analysis data): its analysis data's first dataset, else its
# dataset, else its population's; NA when none
.n_rows_from <- function(x, ad, r) {
  d <- r$data %||% NA
  if (!is.na(d)) return(.adata_dataset(ad, d))
  if (!is.na(r$dataset %||% NA)) return(r$dataset)
  p <- r$population_id %||% NA
  if (is.na(p)) NA_character_ else x$populations$dataset[match(p, x$populations$population_id)]
}

# The conditions that keep an analysis's rows of its dataset `ds`: its
# population's (when the population is of that dataset), its analysis data's
# and those it is made from, its own -- R text, in order
.n_rows_where <- function(x, ad, r, ds) {
  d <- r$data %||% NA
  ch <- if (!is.na(d)) .adata_chain(ad, d)
  p <- if (!is.na(d)) .adata_pop(ad, d) else r$population_id %||% NA
  k <- match(p, x$populations$population_id)
  pw <- if (!is.na(k) && identical(toupper(x$populations$dataset[k]), toupper(ds))) {
    x$populations$where[k]
  }
  w <- c(pw, ad$where[match(ch, ad$data_id)], r$where %||% NA)
  w[!is.na(w)]
}

# The subject sets an analysis's rows are joined to, as the ARD program joins
# them (R/ard_adata.R), each a dataset and the conditions that keep it: its
# population's subjects when they are of another dataset than `ds`, and the
# analysis data whose subjects it keeps (`subjects_in`, with its own sets)
.n_subject_sets <- function(x, ad, r, ds, seen = character()) {
  d <- r$data %||% NA
  out <- list()
  p <- if (!is.na(d)) .adata_pop(ad, d) else r$population_id %||% NA
  k <- match(p, x$populations$population_id)
  if (!is.na(k) && !identical(toupper(x$populations$dataset[k]), toupper(ds))) {
    w <- x$populations$where[k]
    out <- list(list(dataset = x$populations$dataset[k], where = w[!is.na(w)]))
  }
  s <- if (!is.na(d)) .adata_subjects_of(ad, d)
  if (!is.null(s) && !s %in% seen) {
    sds <- .adata_dataset(ad, s)
    rs <- list(data = s)
    if (!is.na(sds)) {
      out <- c(out, list(list(dataset = sds, where = .n_rows_where(x, ad, rs, sds))),
               .n_subject_sets(x, ad, rs, sds, c(seen, s)))
    }
  }
  out
}

# The dataset whose subjects' columns an analysis data takes (`add`, a
# denominator's groups: .adata_add_from()'s data, else its set's); NA when
# none
.n_add_dataset <- function(x, ad, id) {
  f <- .adata_add_from(ad, id)
  if (is.na(f)) return(NA_character_)
  if (f %in% ad$data_id) return(.adata_dataset(ad, f))
  pid <- x$populations$population_id
  x$populations$dataset[match(f, paste0("pop_", .r_name(pid)))]
}

# Of the variables `vars`, those whose values an analysis counts as the
# study's data has them (`r` a row of the analyses sheet, `ad` its report's
# analysis data): none when its rows are made by R the check does not run
# (a row's `code` or `then`, the analysis's own `code`) or, for the counts
# (`counts`), reduced to one record a subject (`distinct`: the record kept
# is not known here; the N's rows read whole only miss a difference); else
# those no `derive` on the way (its analysis data's, its own; not one that only
# makes the missing values a level) makes.  The
# values a program makes cannot be compared: nothing is said of them (as
# for a condition that cannot be run)
.n_known_vars <- function(ad, r, vars, counts = TRUE) {
  d <- r[["data"]] %||% NA
  ch <- if (!is.na(d)) .adata_chain(ad, d)
  rows <- ad[match(ch, ad$data_id), , drop = FALSE]
  col <- function(df, k) if (k %in% names(df)) as.character(df[[k]]) else character()
  made <- c(col(rows, "code"), col(rows, "then"), if (counts) col(rows, "distinct"), col(r, "code"))
  if (any(!is.na(made) & nzchar(made))) return(character())
  # (a derive that only gives the missing values a level of their own,
  # missing_level() / post_missing_level(), changes no value that is counted)
  dv <- unlist(lapply(stats::na.omit(c(col(rows, "derive"), col(r, "derive"))), .split_bar))
  dv <- dv[!grepl("^\\s*[A-Za-z.][A-Za-z0-9._]*\\s*=\\s*(post_)?missing_level\\(", dv)]
  setdiff(vars, .derive_names(dv))
}

# The rows of `df` the conditions keep (one value: all rows or none); NULL
# when one cannot be run here (a derived column, a function of the study's
# own): the rows are not known, so the checks that need them do not run, and
# the report's not-checked row says so (R/check_spec_not_checked.R; `id` and
# `at` say which report and analysis)
.n_keep <- function(df, where, id = NA_character_, at = "") {
  for (w in where) {
    e <- tryCatch(parse(text = w, keep.source = FALSE)[[1L]], error = function(err) NULL)   # safe: a condition that does not read is the other checks' row
    r <- if (!is.null(e)) .nc_eval(e, df)
    k <- r$value
    if (is.logical(k) && length(k) == 1L) k <- rep(k, nrow(df))
    if (!is.logical(k) || length(k) != nrow(df)) {
      # (a condition that does not read is the other checks' row; one that
      # reads and cannot be run here, or gives no TRUE/FALSE for the
      # records, is said in the report's not-checked row)
      if (!is.null(r)) {
        why <- r$why %||% "it gives no TRUE/FALSE for the records"
        .nc_add("condition", id, what = if (nzchar(at)) paste0(at, ":") else "",
                why = sprintf("`%s` could not be run: %s", w, why), gone = r$gone)
      }
      return(NULL)
    }
    df <- df[!is.na(k) & k, , drop = FALSE]
  }
  df
}

# The rows of `df` whose subjects are in each of the sets (.n_subject_sets();
# `get_df` reads a dataset); NULL when a set cannot be read or kept
.n_keep_subjects <- function(df, sets, subj, get_df) {
  for (st in sets) {
    sd <- get_df(st$dataset)
    sd <- if (!is.null(sd)) .n_keep(sd, st$where)
    if (is.null(sd) || !subj %in% names(sd)) return(NULL)
    df <- df[df[[subj]] %in% sd[[subj]], , drop = FALSE]
  }
  df
}

# What to look at, from the ARD definition alone (no data): one item a
# report, BIGN analysis and analysis grouping by its variable from another
# dataset -- not when the analysis's data takes the variable from the
# subjects (`add` of its data or of one it is made from; a group a
# denominator of the same data counts by, .den_needs(): the ARD program
# replaces the records' value with the subjects')
.n_count_pairs <- function(x, ids) {
  a <- .normalize_ard_sheet(x$analyses %||% data.frame(), "analyses")
  if (!nrow(a)) return(list())
  keys <- tfl_ard_methods()
  out <- list()
  for (o in intersect(unique(stats::na.omit(a$output_id)), ids)) {
    ao <- a[a$output_id %in% o, , drop = FALSE]
    bn <- which(ao$analysis_id %in% .bign_id)
    if (!length(bn) || nrow(ao) < 2L) next
    ad <- .adata_of(.adata_sheet(x), o)
    d <- .data_col(ao)
    src <- paste(ao$dataset, ao$population_id, ao$where, sep = "\r")
    grp <- function(i) unlist(lapply(c(ao$by[i], ao$strata[i] %||% NA), .split_bar))
    # (the subjects' value is the N's only when the subjects are of the N's
    # dataset: an N of ADPC's subjects and the columns of ADSL's differ)
    taken <- function(i, db) {
      if (!is.na(d[i])) {
        fd <- .n_add_dataset(x, ad, d[i])
        if (!is.na(fd) && !identical(toupper(fd), toupper(db))) return(character())
      }
      same <- if (!is.na(d[i])) which(d %in% d[i]) else which(is.na(d) & src == src[i])
      add <- if (!is.na(d[i])) unlist(lapply(.adata_chain(ad, d[i]), function(k)
        .split_bar(ad$add[match(k, ad$data_id)])))
      c(add, unlist(lapply(same, function(j) .den_needs(ao[j, ], keys))))
    }
    for (b in bn) {
      vb <- unique(c(.split_bar(ao$variables[b]), grp(b)))
      db <- .n_rows_from(x, ad, ao[b, ])
      if (!length(vb) || is.na(db)) next
      for (i in setdiff(seq_len(nrow(ao)), bn)) {
        v <- setdiff(intersect(vb, grp(i)), taken(i, db))
        # (values the program makes or reduces on either side: not compared)
        v <- intersect(.n_known_vars(ad, ao[i, ], v), .n_known_vars(ad, ao[b, ], v, counts = FALSE))
        di <- .n_rows_from(x, ad, ao[i, ])
        if (!length(v) || is.na(di) || identical(toupper(di), toupper(db))) next
        out[[length(out) + 1L]] <- list(
          output_id = o, bign = ao$analysis_id[b], analysis = ao$analysis_id[i], vars = v,
          n_dataset = db, n_where = .n_rows_where(x, ad, ao[b, ], db),
          n_subjects = .n_subject_sets(x, ad, ao[b, ], db),
          dataset = di, where = .n_rows_where(x, ad, ao[i, ], di),
          subjects = .n_subject_sets(x, ad, ao[i, ], di))
      }
    }
  }
  out
}

# The warnings: the subjects of the N's rows whose records (the counts' rows)
# carry another value of the variable.  `adam` as .check_ne_na_rows() takes
# it; the data are read only for the pairs above, each dataset once
.check_n_rows <- function(study, adam, ids, get_df = NULL) {
  if (is.null(adam) || isFALSE(adam) || is.null(study$dir)) return(.check_rows())
  x <- tryCatch(suppressMessages(suppressWarnings(.check_ard_spec(study))),
                error = function(e) NULL)
  if (is.null(x)) return(.check_rows())
  pairs <- .n_count_pairs(x, ids)
  if (!length(pairs)) return(.check_rows())
  get_df <- get_df %||% .ne_na_reader(study, adam)
  if (is.null(get_df)) return(.check_rows())
  subj <- .subject_key(x)
  rows <- list(.check_rows())
  for (pr in pairs) {
    dn <- get_df(pr$n_dataset)
    dr <- get_df(pr$dataset)
    if (!is.null(dn) && !is.null(dr)) rows[[length(rows) + 1L]] <- .n_pair_rows(pr, dn, dr, subj, get_df)
  }
  out <- do.call(rbind, rows)
  out[!duplicated(out), , drop = FALSE]
}

# One pair's warnings (.n_count_pairs()'s item `pr`), on the N's data `dn`
# and the counts' data `dr` (each kept by its conditions here, and by the
# subjects it is joined to when `get_df` reads their datasets): a variable
# both carry, with the subject key, whose value of a subject's records is
# none of its value in the N's rows.  Rows that cannot be known: none
.n_pair_rows <- function(pr, dn, dr, subj, get_df = NULL) {
  rows <- list(.check_rows())
  dn <- .n_keep(dn, pr$n_where)
  dr <- .n_keep(dr, pr$where)
  if (is.function(get_df)) {
    if (!is.null(dn)) dn <- .n_keep_subjects(dn, pr$n_subjects, subj, get_df)
    if (!is.null(dr)) dr <- .n_keep_subjects(dr, pr$subjects, subj, get_df)
  }
  if (is.null(dn) || is.null(dr)) return(rows[[1L]])
  for (v in pr$vars) {
    if (!all(c(subj, v) %in% names(dn)) || !all(c(subj, v) %in% names(dr))) next
    key <- function(df) paste(as.character(df[[subj]]), as.character(df[[v]]), sep = "\r")
    off <- dr[[subj]] %in% dn[[subj]] & !key(dr) %in% key(dn)
    who <- unique(as.character(dr[[subj]][off]))
    if (!length(who)) next
    vals <- function(df) paste(unique(as.character(df[[v]][as.character(df[[subj]]) == who[1L]])),
                               collapse = ", ")
    rows[[length(rows) + 1L]] <- .check_rows(
      output_id = pr$output_id, part = "ard", item = paste("analysis", pr$analysis, "/ by"),
      level = "warning", message = sprintf(paste0(
        "the header N (%s) counts %s's %s and analysis %s counts %s's: they differ for %d ",
        "subject%s of the data (%s: %s in %s, %s in %s), counted under another group than in ",
        "the N. If the two must agree, take the N's value (`add: %s` on the analysis data)"),
        pr$bign, toupper(pr$n_dataset), v, pr$analysis, toupper(pr$dataset), length(who),
        if (length(who) == 1L) "" else "s", who[1L], vals(dn), toupper(pr$n_dataset), vals(dr),
        toupper(pr$dataset), v))
  }
  do.call(rbind, rows)
}
