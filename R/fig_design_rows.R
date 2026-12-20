# ============================================================================
#  A figure design's data steps as a report's data (spec 1-10, #1268): the
#  report the designer writes has data rows and analysis items only, never
#  the old `data: {source: code, steps}` map.  The design itself keeps its
#  steps (the designer's own state); this is what it writes into a report,
#  and .fig_rows_as_steps() what it reads back from one.
#
#  * Each object the steps make is a data row (`read`: `{id, from}`), the
#    report's analysis set on its subjects row (`{id: adsl_sub, from: ADSL,
#    population}`) and a records row `subjects_in:` it.
#  * A step on a row's records is that row's key where one says it (param,
#    flag, filter: `where`; derive: `derive`), else R piped onto it as its
#    `then:` (time_unit, levels, rank, join, a filter after `then:`).  A
#    key never goes after a later stage's key: then it is `then:` too.
#  * A code step is a row of `code:` (the object it keeps).
#  * A statistics step (survfit, summary ...) is an analysis item that is an
#    object (`type: model` / `value`, `data:` the row it reads, `code:` the
#    call on `data`), as f_km's km_fit; an `ard` step an analysis row of
#    its own (`method: custom`); a step on such an object adds to its code.
# ============================================================================

# the dplyr verbs a step's R calls, qualified (a data row's R runs where
# dplyr may not be attached)
.fig_dplyr_verbs <- c("filter", "mutate", "arrange", "left_join", "semi_join", "inner_join",
                      "select", "group_by", "summarise", "ungroup", "count", "row_number",
                      "desc", "n", "distinct", "bind_rows")
.fig_qualify <- function(txt) {
  pat <- sprintf("(?<![A-Za-z0-9_.:$])(%s)\\(", paste(.fig_dplyr_verbs, collapse = "|"))
  gsub(pat, "dplyr::\\1(", txt, perl = TRUE)
}

# One step's R as a pipe fragment on its input (`filter(x)`, `tte_time("months")`),
# NULL when the step is statements of its own (a filter that counts what it
# drops)
.fig_step_pipe <- function(s) {
  s[["in"]] <- ".x"
  s[["out"]] <- ".x"
  r <- .fig_steps_code(list(s))
  txt <- paste(r$code[nzchar(r$code)], collapse = "\n")
  head <- ".x <- .x |>\n  "
  if (!startsWith(txt, head)) return(NULL)
  substring(txt, nchar(head) + 1L)
}

#' @noRd
# The design's steps `steps` (and its analysis set `population`) as the
# report's data rows and analysis items: list(data, analysis), each in the
# file's form (`then:` and `code:` tfl_r)
.fig_steps_as_rows <- function(steps, population = NULL) {
  steps <- Filter(is.list, steps %||% list())
  pop <- .na_scalar(population)
  rows <- list()
  items <- list()
  stage <- list()
  io <- .fig_step_io(steps)
  subj_ds <- .subject_data()
  subj_id <- paste0(tolower(subj_ds), "_sub")
  v <- function(s, f) .fv(s, f, s$step)
  add_then <- function(id, frag) {
    old <- rows[[id]]$then
    rows[[id]]$then <<- if (is.null(old)) frag else paste0(old, " |>\n  ", frag)
    stage[[id]] <<- 9L
  }
  item_more <- function(id, txt, pipe) {
    old <- items[[id]]$code
    items[[id]]$code <<- if (pipe) paste0(old, " |>\n  ", txt) else
      paste(c(paste(id, "<-", old), txt, id), collapse = "\n")
  }
  key_or_then <- function(id, key, at, val, frag) {
    if ((stage[[id]] %||% 0L) > at) return(add_then(id, frag))
    stage[[id]] <<- at
    if (identical(key, "where")) {
      old <- rows[[id]]$where
      rows[[id]]$where <<- if (is.null(old)) val else paste0("(", old, ") & (", val, ")")
    } else if (identical(key, "derive")) {
      rows[[id]]$derive <<- c(rows[[id]]$derive, val)
    }
  }
  # (the subjects row: when a step reads a dataset, or there is no step --
  # a figure of its own R reads the subjects, `adsl_sub`)
  if (!is.na(pop) && (!length(steps) || any(vapply(steps, function(s) identical(s$step, "read") &&
                                                     is.null(.fig_read_data(s)), NA)))) {
    rows[[subj_id]] <- list(id = subj_id, from = subj_ds, population = pop)
  }
  for (i in seq_along(steps)) {
    s <- steps[[i]]
    k <- s$step %||% ""
    a <- io[[i]][["in"]]
    o <- io[[i]][["out"]]
    if (identical(k, "read")) {
      dd <- .fig_read_data(s)
      ds <- toupper(v(s, "dataset") %||% "")
      if (!is.null(dd)) {
        rows[[o]] <- list(id = o, from = dd)
      } else if (!is.na(pop) && identical(ds, subj_ds)) {
        # (the subjects themselves: the set's row, by the object's name)
        if (identical(o, subj_id)) next
        rows[[o]] <- list(id = o, from = subj_id)
      } else {
        rows[[o]] <- list(id = o, from = ds)
        if (!is.na(pop)) rows[[o]]$subjects_in <- subj_id
      }
      next
    }
    if (identical(k, "ard")) {
      args <- .named(v(s, "args"))
      call <- sprintf("%s(%s)", v(s, "fn"), paste(c("data", if (length(args)) paste(names(args), "=", args)),
                                                   collapse = ", "))
      items[[length(items) + 1L]] <- list(id = v(s, "analysis_id"), method = "custom",
                                          data = s[["in"]], code = call)
      names(items)[length(items)] <- paste0(".ard", i)
      next
    }
    if (k %in% c("survfit", "summary", "summary_by", "rate", "count", "function", "ard_stats")) {
      nm <- o
      r <- .fig_stats_code(list(s), src = "data")
      txt <- paste(r$code[nzchar(r$code)], collapse = "\n")
      txt <- sub(paste0("^", nm, " <- "), "", txt)
      src <- if (identical(k, "ard_stats")) names(rows)[1L] else a
      if (src %in% names(items)) {
        # (on another object of the analysis: its code, then this one)
        txt <- gsub("\\bdata\\b", src, txt)
        src <- items[[src]]$data
      }
      items[[nm]] <- list(id = nm, type = if (k %in% c("survfit", "function")) "model" else "value",
                          data = src, code = .fig_qualify(txt))
      next
    }
    if (identical(k, "subset")) {
      ds <- toupper(v(s, "dataset"))
      from <- .split_vals(v(s, "from_df"))
      rows[[o]] <- list(id = o, from = if (ds == "DF") "df" else ds)
      if (!is.null(v(s, "where"))) rows[[o]]$where <- v(s, "where")
      if (length(from)) {
        rows[[o]]$then <- .fig_qualify(sprintf("inner_join(df |> select(%s), by = %s)",
                                               paste(c(v(s, "by"), from), collapse = ", "), q(v(s, "by"))))
      }
      next
    }
    if (identical(k, "code")) {
      txt <- paste(as.character(s$code), collapse = "\n")
      keep <- if (!is.na(o)) o else .code_one_target(txt)
      body <- c(if (!is.null(s$label)) paste("#", s$label), txt)
      if (!is.na(a) && a %in% names(items)) {
        item_more(a, paste(body, collapse = "\n"), pipe = FALSE)
        next
      }
      if (keep %in% names(rows)) {
        # (it changes a row above: that row its input, under a name of its own)
        old <- paste0(keep, "_in")
        rows[[keep]]$id <- old
        names(rows)[names(rows) == keep] <- old
        for (j in seq_along(rows)) {
          for (f in c("from", "subjects_in")) if (identical(rows[[j]][[f]], keep)) rows[[j]][[f]] <- old
        }
        for (j in seq_along(items)) if (identical(items[[j]]$data, keep)) items[[j]]$data <- old
        body <- c(paste(keep, "<-", old), body)
      }
      rows[[keep]] <- list(id = keep, code = paste(c(body, keep), collapse = "\n"))
      next
    }
    # a step on the records (.fig_row_steps)
    if (is.na(a)) next
    if (a %in% names(items)) {
      frag <- .fig_step_pipe(s)
      if (!is.null(frag)) item_more(a, .fig_qualify(frag), pipe = TRUE)
      next
    }
    if (!identical(a, o)) rows[[o]] <- list(id = o, from = a)
    id <- o
    vals <- .split_vals(v(s, "value"))
    frag <- .fig_step_pipe(s)
    frag <- if (!is.null(frag)) .fig_qualify(frag)
    switch(k,
      param = key_or_then(id, "where", 1L, if (length(vals) == 1L) sprintf("%s == %s", v(s, "variable"), q(vals))
                          else sprintf("%s %%in%% %s", v(s, "variable"), vec_code(vals)), frag),
      flag = key_or_then(id, "where", 1L, sprintf("%s == %s", v(s, "variable"), q(v(s, "value"))), frag),
      filter = if (is.null(v(s, "warn"))) key_or_then(id, "where", 1L, v(s, "expr"), frag) else {
        # (the rows it leaves out counted and said: its own lines, a row of code)
        nm <- paste0(id, "_kept")
        code <- .fig_qualify(.fig_filter_warn_code(id, nm, v(s, "expr"), v(s, "warn"), v(s, "label")))
        rows[[nm]] <- list(id = nm, code = paste(c(code, nm), collapse = "\n"))
      },
      derive = key_or_then(id, "derive", 3L, stats::setNames(list(v(s, "expr")), v(s, "variable")), frag),
      if (!is.null(frag)) add_then(id, frag))
  }
  out_rows <- lapply(unname(rows), function(r) {
    for (f in c("then", "code")) if (!is.null(r[[f]])) r[[f]] <- tfl_r(r[[f]])
    if (!is.null(r$where)) r$where <- tfl_r(r$where)
    r
  })
  out_items <- lapply(unname(items), function(it) {
    it$code <- tfl_r(it$code)
    it
  })
  list(data = out_rows, analysis = out_items)
}

#' @noRd
# A figure report's data rows and analysis items (as the report holds them)
# read back as design steps: what the designer opens.  Lossy: a row's
# `where` comes back as one filter step (not the param / flag it was
# written from), `derive` as derive steps, `then:` and `code:` as code
# steps, a value or model item as a code step of its own (its `out` its
# id), an ARD item as an `ard` step; the subjects row (the analysis set)
# is the report's population, no step.
.fig_rows_as_steps <- function(rows, items = list()) {
  steps <- list()
  subj <- character()
  for (r in Filter(is.list, rows %||% list())) {
    id <- as.character(r$id %||% "df")
    if (!is.null(r$population) && toupper(as.character(r$from %||% "")) == .subject_data()) {
      subj <- c(subj, id)
      next
    }
    if (!is.null(r$code)) {
      steps[[length(steps) + 1L]] <- list(step = "code", out = id, code = as.character(r$code))
      next
    }
    from <- as.character(r$from %||% "")
    steps[[length(steps) + 1L]] <- if (from %in% c(subj, vapply(steps, function(z) z$out %||% "", ""))) {
      list(step = "read", data = from, out = id)
    } else {
      list(step = "read", dataset = from, out = id)
    }
    if (!is.null(r$where)) steps[[length(steps) + 1L]] <- list(step = "filter", expr = as.character(r$where))
    d <- r$derive
    if (is.character(d) && length(d) == 1L) {
      for (p in trimws(strsplit(d, "|", fixed = TRUE)[[1L]])) {
        steps[[length(steps) + 1L]] <- list(step = "derive", variable = trimws(sub("=.*$", "", p)),
                                            expr = trimws(sub("^[^=]*=", "", p)))
      }
    } else if (is.list(d)) {
      for (n in names(d)) steps[[length(steps) + 1L]] <- list(step = "derive", variable = n,
                                                               expr = as.character(d[[n]]))
    }
    if (!is.null(r$then)) {
      steps[[length(steps) + 1L]] <- list(step = "code", `in` = id, out = id,
                                          code = sprintf("%s <- %s |>\n  %s", id, id, as.character(r$then)))
    }
  }
  for (it in Filter(is.list, items %||% list())) {
    id <- as.character(it$id)
    if (identical(it$method, "custom") && is.null(it$type)) {
      steps[[length(steps) + 1L]] <- list(step = "ard", analysis_id = id, `in` = it$data,
                                          fn = sub("\\(.*$", "", as.character(it$code)))
      next
    }
    steps[[length(steps) + 1L]] <- list(step = "code", out = id,
                                        code = sprintf("%s <- local({\n  data <- %s\n  %s\n})", id,
                                                       as.character(it$data %||% "df"), as.character(it$code)))
  }
  steps
}

#' What a report's content reads
#'
#' Whether a report's content reads its ARD or records -- a data row: a
#' listing's records, a records table's rows, a figure's data rows.
#'
#' @param output A report ([tfl_output()]).
#' @return A list: `kind` (`"ard"` or `"records"`) and `data` (the object
#'   it reads: the ARD's name, or the data row's id; `NA` when not known).
#' @examples
#' o <- tfl_output("L-1", "listing", template = NULL, data = list(source = "dataset", data = "adae_sub"),
#'                 ard = list(analysis_data = list(list(id = "adae_sub", from = "ADAE"))))
#' tfl_content_source(o)
#' @export
tfl_content_source <- function(output) {
  if (!inherits(output, "tfl_output")) .ard_stop("tfl_content_source(): `output` is a report, tfl_output().")
  d <- output$data
  map <- if (is.list(d) && !is.null(names(d))) d else list()
  last_row <- function() {
    rows <- .data_rows(output)
    if (length(rows)) .na_scalar(unlist(rows[[length(rows)]][["id"]])) else NA_character_
  }
  if (identical(output$kind, "listing") || identical(output$kind, "figure") ||
      identical(as.character(map[["source"]] %||% ""), "dataset")) {
    got <- .na_scalar(unlist(map[["data"]] %||% map[["dataset"]]))
    return(list(kind = "records", data = if (is.na(got)) last_row() else got))
  }
  list(kind = "ard", data = .na_scalar(unlist(map[["object"]] %||% "ard")))
}
