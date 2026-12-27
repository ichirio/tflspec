# ============================================================================
#  tfl_check_spec(): a condition's variable the data lack, and a blank asked
#  for where the data have none (SR1542, SR1543)
# ============================================================================
#
#  Spec 1-10-17-8 (SR1542), 1-10-17-9 (SR1543); the rules are K37 and K38.
#  A condition (a data row's `where`, a template's default too, an analysis's,
#  a population's or a record set's of data.yml, a row of `t_event`'s
#  `events`), written as R or as a map of variable and value, that reads a
#  variable the data do not have: an error, with the nearest name there is.
#  Said only where the check is sure the columns are known:
#    - the dataset is read from the study's data (`adam`), and the columns
#      are those of the dataset and of what the report's rows make or bring
#      (`add`, `derive`, `join`, the data rows above, the dataset's and the
#      population's own `derive`: .sby_columns());
#    - not for a row with `code`, `then` or `keep` (R steps: the columns they
#      make are not known), nor a condition that reaches outside the data:
#      `x$y`, `@`, `pkg::f`, `.data`, `.env`, `!!`, a constant or a function
#      of base R (`pi`, `letters`).
#  K38 (a note): a blank, `X %in% c(NA, "")` (what `~` in a map is), for a
#  variable the data have, where the data have not one blank value.

.where_cols_vars <- function(txt) {
  if (grepl("[$@]|::|[.]data\\b|[.]env\\b|!!|\\{", txt)) return(NULL)
  e <- tryCatch(parse(text = txt, keep.source = FALSE), error = function(err) NULL)
  if (is.null(e) || !length(e)) return(NULL)
  v <- unique(unlist(lapply(as.list(e), all.vars), use.names = FALSE))
  v[!vapply(v, exists, NA, envir = baseenv())]
}

# the variables of `V %in% c(NA, "")` (or `is.na(V) | V == ""`) in a condition: a blank asked for
.where_cols_blanks <- function(txt) {
  e <- tryCatch(parse(text = txt, keep.source = FALSE), error = function(err) NULL)
  out <- character()
  walk <- function(x) {
    if (!is.call(x)) return(invisible())
    if (identical(x[[1L]], as.name("|"))) {
      parts <- character()
      flat <- function(y) {
        if (is.call(y) && identical(y[[1L]], as.name("|"))) { flat(y[[2L]]); flat(y[[3L]]) } else parts <<- c(parts, paste(deparse(y), collapse = ""))
      }
      flat(x)
      na <- sub("^is[.]na\\((.*)\\)$", "\\1", parts[grepl("^is[.]na\\(.*\\)$", parts)])
      em <- sub("^(.*) == \"\"$", "\\1", parts[grepl("^.* == \"\"$", parts)])
      out <<- c(out, intersect(na, em))
    }
    # (`X %in% c("Y", NA, "")`: the form a map's `~` is written in)
    if (identical(x[[1L]], as.name("%in%")) && is.call(x[[3L]]) && identical(x[[3L]][[1L]], as.name("c"))) {
      v <- as.list(x[[3L]])[-1L]
      na <- any(vapply(v, function(z) is.atomic(z) && length(z) == 1L && is.na(z), NA))
      if (na && any(vapply(v, identical, NA, ""))) out <<- c(out, paste(deparse(x[[2L]]), collapse = ""))
    }
    for (y in as.list(x)[-1L]) walk(y)
  }
  for (ex in as.list(e)) walk(ex)
  unique(out)
}

# The columns a data row's condition can read: those of what it is made from
# (a dataset, or a data row above it, as .sby_columns() knows them), and those
# the row brings or makes itself; NULL when they are not known (`code:`)
.where_cols_row <- function(x, ad, id, get_df) {
  r <- ad[match(id, ad$data_id), , drop = FALSE]
  if (!nrow(r) || !is.na(r$code %||% NA)) return(NULL)
  base <- .sby_columns(x, ad, r$from, get_df)
  if (is.null(base)) return(NULL)
  pd <- x$populations$derive[x$populations$population_id %in% r$population_id]
  unique(c(base, .split_bar(r$add), .derive_names(c(r$derive, pd)), .join_names(r$join %||% NA)))
}

# The conditions a template's arguments carry that no data row or analysis
# row holds as a condition (`blq`, which a step of the template makes a
# derive of): each a candidate on the data the argument's choices name
# (`vars(pc_sub)`), as the report's data row of that id is made
.where_param_cands <- function(study, ids, outs, ad, have) {
  cand <- list()
  for (id in ids) {
    t <- outs[[id]]$template
    if (is.null(t) || !.is_tpl_spec(t) || !.tpl_is_file_name(t$name)) next
    d <- tryCatch(.tpl_defaults(t$name, study), error = function(e) NULL)
    if (is.null(d)) next
    given <- tryCatch(.tpl_args_placed(t)$args, error = function(e) list())
    df <- d$defs[d$defs$input %in% "condition" & grepl("^vars\\(.+\\)$", d$defs$choices %||% NA_character_), , drop = FALSE]
    for (p in intersect(names(given), df$name)) {
      txt <- .dropped_cond_text(given[[p]])
      if (is.null(txt) || paste(id, txt) %in% have) next
      did <- sub("^vars\\((.+)\\)$", "\\1", df$choices[df$name == p])
      ds <- tryCatch(.adata_dataset(.adata_of(ad, id), did), error = function(e) NA_character_)
      if (length(ds) != 1L || is.na(ds)) next
      cand[[length(cand) + 1L]] <- list(output_id = id, tag = paste0("template `", p, "`"), where = txt,
                                        dataset = ds, src = "param", row = did)
    }
  }
  cand
}

.check_where_columns_rows <- function(study, adam, ids, outs, get_df = NULL) {
  if (is.null(adam) || isFALSE(adam) || is.null(study$dir) || !length(ids)) return(.check_rows())
  get_df <- get_df %||% .ne_na_reader(study, adam)
  if (is.null(get_df)) return(.check_rows())
  x <- tryCatch(suppressMessages(suppressWarnings(.check_ard_spec(study))), error = function(e) NULL)
  if (is.null(x)) return(.check_rows())
  ad <- .adata_sheet(x)
  an <- x$analyses
  cand <- .check_condition_cands(x, ids, study_rows = FALSE, conditions = TRUE)
  cand <- Filter(function(cd) cd$src %in% c("data", "analysis", "condition", "population", "record"), cand)
  cand <- c(cand, .where_param_cands(study, ids, outs, ad, vapply(cand, function(cd) paste(cd$output_id, cd$where), "")))
  rows <- list(.check_rows())
  cols_of <- function(cd) {
    if (cd$src %in% c("population", "record")) {
      cols <- .sby_columns(x, ad[0L, , drop = FALSE], cd$dataset, get_df)
      if (is.null(cols)) return(NULL)
      d <- if (identical(cd$src, "population")) x$populations$derive[x$populations$population_id %in% cd$row]
      return(unique(c(cols, .derive_names(d %||% NA))))
    }
    if (is.na(cd$output_id)) return(NULL)
    adr <- .adata_of(ad, cd$output_id)
    id <- if (cd$src %in% c("data", "param")) cd$row else {
      k <- match(paste(cd$output_id, cd$row), paste(an$output_id, an$analysis_id))
      dat <- if (is.na(k)) NA_character_ else .data_col(an)[k]
      if (is.na(dat)) cd$dataset else dat
    }
    # (a data row's own condition runs before its `add`, `derive`, `join` and `then`: the
    # columns of what it is made from; those the row brings or makes are let through too)
    cols <- if (cd$src %in% c("data", "param") && id %in% adr$data_id) .where_cols_row(x, adr, id, get_df) else .sby_columns(x, adr, id, get_df)
    if (is.null(cols)) return(NULL)
    # (an analysis's own derive: its condition reads the columns after it)
    if (identical(cd$src, "analysis")) {
      k <- match(paste(cd$output_id, cd$row), paste(an$output_id, an$analysis_id))
      if (!is.na(k)) cols <- c(cols, .derive_names(an$derive[k] %||% NA))
    }
    cols
  }
  said <- character()
  for (cd in cand) {
    vars <- .where_cols_vars(cd$where)
    if (!length(vars)) next
    cols <- cols_of(cd)
    if (is.null(cols)) next
    pre <- if (is.na(cd$output_id)) "" else paste0(cd$output_id, ": ")
    # (what any step of the report writes: a word of its R is let through, it may make the column)
    own <- if (is.na(cd$output_id)) "" else {
      d <- .adata_of(ad, cd$output_id)
      # (a template argument's condition: the steps of the data row it reads, not of the rows that use it)
      if (identical(cd$src, "param")) d <- d[d$data_id %in% cd$row, , drop = FALSE]
      paste(unlist(d[intersect(c("add", "derive", "then", "code", "join", "keep"), names(d))]), collapse = "\n")
    }
    word <- function(v) grepl(paste0("(^|[^A-Za-z0-9._])", gsub(".", "[.]", v, fixed = TRUE), "([^A-Za-z0-9._]|$)"), own)
    for (v in setdiff(vars, cols)) {
      if (word(v)) next
      # (a template's condition runs on its data row and on its analyses' rows: said once)
      key <- paste(cd$output_id, cd$dataset, v, cd$where, sep = "\r")
      if (key %in% said) next
      said <- c(said, key)
      n <- .near_name(v, cols)
      rows[[length(rows) + 1L]] <- .check_rows(
        output_id = cd$output_id, part = "ard", item = paste(cd$tag, "/ where"), level = "error", rule = "K37",
        message = sprintf("%s%s: `%s` is not a column of %s (the condition `%s`).%s", pre, cd$tag, v, cd$dataset,
                          cd$where, if (is.na(n)) "" else sprintf(" Did you mean `%s`?", n)))
    }
    # (a blank asked for: the data's own column, not one a step makes)
    df <- tryCatch(get_df(cd$dataset), error = function(e) NULL)
    if (!is.data.frame(df)) next
    for (v in intersect(.where_cols_blanks(cd$where), intersect(names(df), setdiff(cols, vars[0L])))) {
      v <- gsub("^`|`$", "", v)
      if (!v %in% names(df)) next
      col <- df[[v]]
      if (any(is.na(col) | as.character(col) %in% "")) next
      key <- paste("blank", cd$output_id, cd$dataset, v)
      if (key %in% said) next
      said <- c(said, key)
      rows[[length(rows) + 1L]] <- .check_rows(
        output_id = cd$output_id, part = "ard", item = paste(cd$tag, "/ where"), level = "note", rule = "K38",
        message = sprintf("%s%s: a blank of `%s` is asked for (`~`), and %s has no blank `%s`.", pre, cd$tag, v, cd$dataset, v))
    }
  }
  out <- do.call(rbind, rows)
  out[!duplicated(out$message), , drop = FALSE]
}
