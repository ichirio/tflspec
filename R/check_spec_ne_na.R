# tfl_check_spec(adam = ): a condition `x != "A"` where x has NA in the data.
# In a filter a row whose x is NA gives NA, and the row is dropped; the
# author who wrote `x != "A"` meant "not A", NA rows included.  The check is
# of the SPEC against the data, at check time only: the generated code is
# what the SPEC says.

# The warnings for the conditions of the ARD definition (populations,
# records, analysis data, analyses: their `where`) that compare a variable
# with `!=` where the data have NA in the variable.  `adam`: TRUE, the
# study's own datasets (spec/data.yml's paths from the study folder, read as
# the program reads them, and only those a `!=` condition applies to, each
# once); FALSE / NULL, none; or the ADaM data (a folder or a named list)
# takes it.  No data, a dataset that is not found and a variable not in it
# give no row.
.check_ne_na_rows <- function(study, adam, ids, study_rows = TRUE, get_df = NULL) {
  if (is.null(adam) || isFALSE(adam) || is.null(study$dir)) return(.check_rows())
  get_df <- get_df %||% .ne_na_reader(study, adam)
  if (is.null(get_df)) return(.check_rows())
  x <- tryCatch(suppressMessages(suppressWarnings(.check_ard_spec(study))),
                error = function(e) NULL)
  if (is.null(x)) return(.check_rows())
  cand <- .check_condition_cands(x, ids, study_rows)
  rows <- list(.check_rows())
  for (cd in cand) {
    # (the data are read for a condition with a `!=` only)
    if (!length(.ne_na_hits(cd$where))) next
    df <- get_df(cd$dataset)
    if (is.null(df)) next
    for (m in .ne_na_messages(cd$where, df, toupper(cd$dataset))) {
      rows[[length(rows) + 1L]] <- .check_rows(
        output_id = cd$output_id, part = "ard", item = paste(cd$tag, "/ where"),
        level = "warning",
        message = sprintf("%s: `where` is `%s`: %s", cd$tag, cd$where, m))
    }
  }
  out <- do.call(rbind, rows)
  out[!duplicated(out), , drop = FALSE]
}

# The conditions of the ARD definition the data checks read, one each: its
# report (NA for a study's own row), what it is (`tag`, `src`: population,
# record, data or analysis, and for a condition row of an analysis
# `condition`), the row's id, the condition (R text) and the dataset it is
# applied to.  A data row's dataset is found through that report's own
# rows (a data id such as rec_sub is a different dataset in each report).
# `conditions`: the condition rows of the analyses too (t_event's events).
.check_condition_cands <- function(x, ids, study_rows = TRUE, conditions = FALSE) {
  ad <- .adata_sheet(x)
  a <- .normalize_ard_sheet(x$analyses %||% data.frame(), "analyses")
  cand <- list()
  add <- function(output_id, tag, where, dataset, src, row = NA_character_) {
    if (is.null(where) || !length(where)) return(invisible())
    for (i in seq_along(where)) {
      if (is.na(where[i]) || is.na(dataset[i])) next
      cand[[length(cand) + 1L]] <<- list(output_id = output_id[i], tag = tag[i], where = where[i],
                                         dataset = dataset[i], src = src, row = row[i])
    }
  }
  # (the dataset a data id is made from, in the rows of its report)
  from_of <- function(oid, data_id) {
    vapply(seq_along(data_id), function(i) {
      if (is.na(data_id[i])) return(NA_character_)
      .adata_dataset(.adata_of(ad, oid[i]), data_id[i])
    }, "")
  }
  if (study_rows) {
    p <- x$populations
    if (is.data.frame(p) && nrow(p)) {
      add(rep(NA_character_, nrow(p)), paste("population", p$population_id), p$where, p$dataset, "population", p$population_id)
    }
    r <- .records_sheet(x)
    if (nrow(r)) add(rep(NA_character_, nrow(r)), paste("record", r$record_id), r$where, r$dataset, "record", r$record_id)
  }
  # (one report's check, `output_id =`: the populations its data rows and
  # analyses name are looked at too, as that report's rows, SR0417)
  if (!study_rows && is.data.frame(x$populations) && nrow(x$populations)) {
    used <- function(df) {
      if (!nrow(df) || is.null(df$population_id)) return(data.frame(o = character(), p = character()))
      df <- df[df$output_id %in% ids & !is.na(df$population_id), , drop = FALSE]
      data.frame(o = df$output_id, p = df$population_id, stringsAsFactors = FALSE)
    }
    u <- unique(rbind(used(ad), used(a)))
    u <- u[!duplicated(u$p), , drop = FALSE]
    p <- x$populations[match(u$p, x$populations$population_id), , drop = FALSE]
    if (nrow(p)) add(u$o, paste("population", p$population_id), p$where, p$dataset, "population", p$population_id)
  }
  if (nrow(ad)) {
    keep <- ad$output_id %in% ids
    add(ad$output_id[keep], paste("analysis data", ad$data_id[keep]), ad$where[keep],
        from_of(ad$output_id[keep], ad$data_id[keep]), "data", ad$data_id[keep])
  }
  if (nrow(a)) {
    keep <- a$output_id %in% ids
    ds <- a$dataset
    dat <- .data_col(a)
    for (i in which(!is.na(dat))) ds[i] <- from_of(a$output_id[i], dat[i])
    add(a$output_id[keep], paste("analysis", a$analysis_id[keep]), a$where[keep], ds[keep], "analysis", a$analysis_id[keep])
  }
  cs <- x$conditions
  if (conditions && is.data.frame(cs) && nrow(cs) && "where" %in% names(cs)) {
    cs <- cs[cs$output_id %in% ids, , drop = FALSE]
    # (a row's own data, else its analysis's)
    own <- if ("data" %in% names(cs)) as.character(cs$data) else rep(NA_character_, nrow(cs))
    item <- .data_col(a)[match(paste(cs$output_id, cs$analysis_id), paste(a$output_id, a$analysis_id))]
    dat <- ifelse(is.na(own) | !nzchar(trimws(own)), item, trimws(own))
    add(cs$output_id, paste("analysis", cs$analysis_id, "/ condition", cs$row), as.character(cs$where),
        from_of(cs$output_id, dat), "condition", cs$analysis_id)
  }
  cand
}

# A function of a dataset's name that gives its data frame, or NULL (not
# found: no warning).  `adam` TRUE: the study's file, read once; else the
# data given.
.ne_na_reader <- function(study, adam) {
  # (a dataset with R of its own, `then:`, is not the file's: not known here)
  made <- .study_catalog(study)
  made <- toupper(made$dataset[!is.na(made$then)])
  if (!isTRUE(adam)) {
    adam <- tryCatch(pp_prep_adam(adam), error = function(e) NULL)
    if (is.null(adam)) return(NULL)
    return(function(dataset) if (!toupper(dataset) %in% made) adam[[toupper(dataset)]])
  }
  cat <- study$data$datasets %||% list()
  have <- toupper(vapply(cat, function(z) as.character(z$dataset %||% NA_character_)[1L], ""))
  seen <- new.env(parent = emptyenv())
  function(dataset) {
    key <- toupper(dataset)
    if (key %in% made) return(NULL)
    if (!is.null(seen[[key]])) return(seen[[key]][[1L]])
    p <- if (key %in% have) as.character(cat[[match(key, have)]]$path %||% NA_character_)[1L]
    df <- NULL
    if (!is.null(p) && !is.na(p) && nzchar(p)) {
      full <- if (grepl("^([A-Za-z]:)?[/\\\\]", p)) p else file.path(study$dir, p)
      if (file.exists(full)) {
        df <- tryCatch(suppressMessages(suppressWarnings(.ai_read_adam(full, key, study))),
                       error = function(e) NULL)
      }
    }
    seen[[key]] <- list(df)
    df
  }
}

# The `var != value` parts of a condition (R text): a list of list(call, var,
# value); none when the text does not parse.
.ne_na_hits <- function(where) {
  e <- tryCatch(parse(text = where, keep.source = FALSE), error = function(err) NULL)
  hits <- list()
  walk <- function(x) {
    if (!is.call(x)) return(invisible())
    h <- .ne_na_part(x)
    if (!is.null(h)) hits[[length(hits) + 1L]] <<- h
    for (y in as.list(x)) if (is.call(y)) walk(y)
  }
  for (ex in as.list(e)) walk(ex)
  hits
}

# The messages of the `var != value` parts of a condition (R text) that drop
# rows of `df` for an NA of the variable; none when the text does not parse.
.ne_na_messages <- function(where, df, ds_name) {
  hits <- .ne_na_hits(where)
  if (!length(hits)) return(character())
  e <- parse(text = where, keep.source = FALSE)
  out <- character()
  seen <- character()
  for (h in hits) {
    if (!h$var %in% names(df)) next
    key <- paste(h$var, deparse1(h$value))
    if (key %in% seen) next
    seen <- c(seen, key)
    n <- .ne_na_dropped(e[[1L]], h, df)
    if (!n) next
    fix <- sprintf("!%s %%in%% %s", h$var, deparse1(h$value))
    out <- c(out, sprintf(
      paste0("`%s` drops %d row%s of %s where %s is NA (a filter keeps only TRUE); ",
             "to keep them write `%s`"),
      deparse1(h$call), n, if (n == 1L) "" else "s", ds_name, h$var, fix))
  }
  out
}

# `var != value` or `value != var` (a bare name and a constant), or NULL
.ne_na_part <- function(x) {
  if (!identical(x[[1L]], as.name("!=")) || length(x) != 3L) return(NULL)
  const <- function(v) {
    if (is.call(v) && identical(v[[1L]], as.name("-")) && length(v) == 2L) v <- v[[2L]]
    (is.character(v) || is.numeric(v) || is.logical(v)) && length(v) == 1L && !is.na(v)
  }
  for (k in 2:3) {
    if (is.name(x[[k]]) && const(x[[5L - k]])) {
      return(list(call = x, var = as.character(x[[k]]), value = x[[5L - k]]))
    }
  }
  NULL
}

# The rows the condition drops for an NA of the variable: those the condition
# with its `!=` written as `!var %in% value` keeps and it does not (the whole
# condition is run on the data); the data's NA count of the variable when the
# condition cannot be run here (a derived column, a function of a package).
.ne_na_dropped <- function(expr, h, df) {
  swap <- function(x) {
    if (!is.call(x)) return(x)
    if (identical(x, h$call)) {
      return(call("!", call("%in%", as.name(h$var), h$value)))
    }
    as.call(lapply(as.list(x), swap))
  }
  kept <- function(ex) {
    r <- .known_eval(ex, df)
    if (is.logical(r) && length(r) == nrow(df)) !is.na(r) & r else NULL
  }
  k0 <- kept(expr)
  k1 <- kept(swap(expr))
  if (is.null(k0) || is.null(k1)) return(sum(is.na(df[[h$var]])))
  sum(k1 & !k0)
}
