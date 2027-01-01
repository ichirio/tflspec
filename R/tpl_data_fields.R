# The map of a series template's data rows: each field of each row, the
# params it reads (spec tflspec 1-10-17 SR1332; tflplanner 3-6-6 .. 3-6-6-3,
# the data card, tflspec#1383 B).  The definition is read once a call
# (.tpl_def(), its `extends:` chain folded); its "{name}" spots are read by
# the resolver's own reader (.tr_spots()), its computed values (`derive:`)
# traced to the params they read.

#' @section tfl_template_data_fields():
#' The data card's map of a series template's data rows (the data card of
#' tflplanner's screen): one row a field of each data row of the
#' template's definition (its `extends:` chain folded), the template's rows
#' in their order, a row's fields in the order of the data row's
#' definitions, `id`, `from`, `population`,
#' `subjects_in`, `subjects_by`, `where`, `add`, `join`, `derive`, `keep`,
#' `levels`, `distinct`, `arrange`, `then`, `code` (a key not in the list,
#' such as `when`, after them, as the row writes it).  A data.frame with
#' the columns:
#'
#' * `order`: 1 .. n, the order above.
#' * `row_id`: the data row's `id`.
#' * `kind`: `"subject"` for a row with `population` (the subjects), else
#'   `"records"` (a row with `subjects_in`, or one made from another row).
#' * `field`: the row's key.
#' * `item`: for a `where` list (its conditions joined by `&`), 1 .. k, a
#'   map row each condition, in the list's order; `NA` for any other field
#'   (a `where` of one condition included).
#' * `input`, `tier`, `rows`, `default`, `default_kind`, `label_en`,
#'   `label_ja`: the key's GUI type, display attribute, the kind of data row
#'   it is for (`subject`, `records`, `all`), what a blank key is (a list
#'   column, as [tfl_arg_defs()] gives it: `subjects_in` `"adsl_sub"`,
#'   `subjects_by` the study's `keys: id`, else USUBJID) and label, from the data row's argument definitions
#'   (`tfl_arg_defs(fn = "data")`): `tier` `required` or `key` shown on the
#'   card, `usual` or `other` folded; `NA` for a key with no definition
#'   (such as `when`).
#' * `text`: the value as written (`!r` code as its text): a list's elements
#'   joined by `", "`, a map's entries written `name: value` and joined by
#'   `", "`, nothing `""`, `!series key` and `!unset` as written.
#' * `params`: a list column, the template's params the field reads, in the
#'   order met: its own `{name}`s of a param, then those its computed values
#'   read.
#' * `via`: a list column, the computed values (`derive:`) the field reads,
#'   itself or through another computed value; none when it reads none.
#' * `edit`: `"param"` when the text is exactly one `{name}` of a param (the
#'   card edits that param's value); `"part"` when the field reads params
#'   besides fixed text, or through a computed value (the card edits the
#'   params in place); `"fixed"` when it reads none (shown read-only).
#'
#' A `{name}` that is neither a param nor a computed value of the template
#' adds to neither `params` nor `via`.
#'
#' With a `report` the template's rows (a row the report adds is not in the
#' map) have these columns more:
#'
#' * `filled`: the value with the report's arguments put in (the report's
#'   value of an argument, else the template's default), as text like `text`
#'   (R code as its text, a `then` as one text with its line ends; for a
#'   `where` of several conditions one `filled` for each, as `text` has).
#'   For `where` and `then` it is the template's own part: **the program
#'   runs `filled` plus what the report adds** (its own conditions and its
#'   `then`, 1-10-17-4 and -5), which a map of the template's rows does not
#'   hold.  For any other key a report overwrites (1-10-17-1), it is the
#'   report's value.  `NA` when there is no value to give.
#' * `state`: `"filled"` (the value is made; a field that reads no argument
#'   is `"filled"` with `filled` = `text`), `"default"` (it reads arguments,
#'   and the report gave none of them: all from the template's defaults),
#'   `"missing"` (an argument it reads is required and has no value yet),
#'   `"error"` (an argument or a computed value it reads cannot be made: the
#'   report's value does not fit, or the computed value stops), `"unset"`
#'   (the report wrote `!unset` for the key, 1-10-17-4 and -5).
#' * `missing`: a list column, the arguments with no value it reads; `note`:
#'   the message of the error for `"error"`, else `NA`.
#'
#' Nothing stops for one argument or computed value that fails: its fields
#' are `"error"` or `"missing"` and the others are made as usual.  A report
#' that cannot be read at all makes every field `"error"`.
#'
#' @param template The template, `"<series>/<template>"` (e.g.
#'   `"tflspec_v1/f_km"`); with `series_dir`, also its bare name.
#' @param series_dir `NULL` (default): the series found as a report's is
#'   ([tfl_series_dir()]); else the series' folder (a study's copy,
#'   `spec/series/tflspec_v1`).  Not used with a `report`: the template is
#'   then read as [tfl_template_resolve()] reads it (`study` gives the
#'   study's copy).
#' @param report `NULL` (default): the map as above.  A report SPEC (a list
#'   or its file, as [tfl_template_resolve()] takes it): the map has four
#'   columns more, `filled`, `state`, `missing` and `note`, for the screen:
#'   each field's value with the report's arguments put in (below).
#' @param study The study, as [tfl_template_resolve()] takes it (for a
#'   `report`); `NULL`: none.
#' @rdname tflspec-for-tflplanner
#' @export
tfl_template_data_fields <- function(template, series_dir = NULL, report = NULL, study = NULL) {
  fn <- "tfl_template_data_fields()"
  if (!is.character(template) || length(template) != 1L || is.na(template) || !nzchar(template)) {
    .ard_stop(fn, ": `template` is one template, \"<series>/<template>\".")
  }
  if (!is.null(report)) {
    return(.tdf_filled(.tdf_add_defs(.tdf_map(.tpl_def(template, attr(.tr_study(study, fn), "study_dir")))),
                       template, report, study))
  }
  if (is.null(series_dir)) {
    if (!grepl("^[^/]+/[^/]+$", template)) {
      .ard_stop(fn, ": write `template` as <series>/<template> (e.g. \"tflspec_v1/f_km\"), or give ",
                "`series_dir`.")
    }
    def <- .tpl_def(template)
  } else {
    if (!is.character(series_dir) || length(series_dir) != 1L || is.na(series_dir) ||
          !dir.exists(series_dir)) {
      .ard_stop(fn, ": `series_dir` is a series' folder.")
    }
    name <- sub("^.*/", "", template)
    leaf <- .series_template_file(series_dir, name)
    if (!file.exists(leaf)) .ard_stop(fn, ": no template ", name, " in ", series_dir, " (no ", leaf, ").")
    def <- .tpl_def_make(paste0(basename(series_dir), "/", name), NULL, "series", leaf)
  }
  out <- .tdf_add_defs(.tdf_map(def))
  attr(out, "values") <- NULL
  out
}

# The map with each field's `input`, `tier` and label from the data row's
# argument definitions, after `field` (and `item`, when the map has one)
.tdf_add_defs <- function(m) {
  d <- tfl_arg_defs(fn = "data")
  i <- match(m$field, d$name)
  add <- c("input", "tier", "rows", "default", "default_kind", "label_en", "label_ja")
  for (k in add) m[[k]] <- if (is.list(d[[k]])) I(unclass(d[[k]])[i]) else d[[k]][i]
  at <- max(match(c("field", "item"), names(m)), na.rm = TRUE)
  rest <- setdiff(names(m), add)
  m[, c(rest[seq_len(at)], add, rest[-seq_len(at)]), drop = FALSE]
}

# The map of a definition as read (.tpl_def()'s)
.tdf_map <- function(def) {
  params <- names(def$params)
  derive <- def$derive
  if (!is.list(derive) || is.null(names(derive))) derive <- list()
  memo <- new.env(hash = TRUE, parent = emptyenv())
  order <- names(.data_row_arg_defs())
  rows <- list()
  vals <- list()
  for (r in def$data %||% list()) {
    if (!is.list(r) || is.object(r)) next
    keys <- names(r)
    # (a row's fields in the order of the data row's definitions, the card's
    # (3-6-6-3); a key not defined after them, as the row writes it)
    keys <- c(intersect(order, keys), setdiff(keys, order))
    kind <- if (!is.null(r[["population"]])) "subject" else "records"
    rid <- .tdf_text(r[["id"]])
    for (k in keys) {
      v <- r[[k]]
      # (a `where` list: a map row each condition, its `item` 1 .. k)
      is_list <- identical(k, "where") && .tdf_is_list(v)
      each <- if (is_list) v else list(v)
      for (j in seq_along(each)) {
        vals[length(rows) + 1L] <- list(each[[j]])
        rows[[length(rows) + 1L]] <- c(list(row_id = rid, kind = kind, field = k,
                                            item = if (is_list) j else NA_integer_),
                                       .tdf_field(each[[j]], params, derive, memo))
      }
    }
  }
  chr <- function(k) vapply(rows, function(x) x[[k]], "")
  lst <- function(k) I(lapply(rows, function(x) x[[k]]))
  out <- data.frame(order = seq_along(rows), row_id = chr("row_id"), kind = chr("kind"),
                    field = chr("field"), item = vapply(rows, function(x) as.integer(x$item), 1L),
                    text = chr("text"), params = lst("params"), via = lst("via"),
                    edit = chr("edit"), stringsAsFactors = FALSE)
  # (each field's value as the definition has it, for the filled map)
  attr(out, "values") <- vals
  out
}

# A value that is a list (not a map, not one `!r`)
.tdf_is_list <- function(v) {
  is.list(v) && !is.object(v) && is.null(names(v))
}

# One field's (or `where` item's) text, params, computed values and edit
.tdf_field <- function(v, params, derive, memo) {
  text <- .tdf_text(v)
  tr <- .tdf_trace_names(.tdf_spots(v), params, derive, memo)
  one <- regmatches(text, regexec(paste0("^", .tr_ref_re, "$"), text, perl = TRUE))[[1L]]
  edit <- if (length(one) == 2L && one[[2L]] %in% params) "param" else
    if (length(tr$params)) "part" else "fixed"
  list(text = text, params = tr$params, via = tr$via, edit = edit)
}

# The "{name}" names of a value, its "{{" and "}}" (a brace each) left out
.tdf_spots <- function(x) {
  s <- unlist(x, use.names = FALSE)
  s <- as.character(s[vapply(s, is.character, NA)])
  s <- gsub("{{", "", gsub("}}", "", s, fixed = TRUE), fixed = TRUE)
  .tr_spots(s)
}

# The params and the computed values that `nms` read, a computed value
# traced through the ones it reads (each traced once a map, in `memo`)
.tdf_trace_names <- function(nms, params, derive, memo) {
  p <- character()
  via <- character()
  for (nm in nms) {
    if (nm %in% params) {
      p <- c(p, nm)
    } else if (nm %in% names(derive)) {
      t <- .tdf_trace_derived(nm, params, derive, memo)
      via <- c(via, nm, t$via)
      p <- c(p, t$params)
    }
  }
  list(params = unique(p), via = unique(via))
}

# One computed value: the params and the computed values it reads
.tdf_trace_derived <- function(nm, params, derive, memo, path = character()) {
  if (!is.null(memo[[nm]])) return(memo[[nm]])
  # (a value that reads itself round: the names met so far)
  if (nm %in% path) return(list(params = character(), via = character()))
  d <- derive[[nm]]
  nms <- .tdf_spots(d)
  # (`given:` names the params bare)
  if (is.list(d) && !is.null(d[["given"]])) nms <- c(nms, as.character(unlist(d[["given"]])))
  p <- character()
  via <- character()
  for (k in unique(nms)) {
    if (k %in% params) {
      p <- c(p, k)
    } else if (k %in% names(derive)) {
      t <- .tdf_trace_derived(k, params, derive, memo, c(path, nm))
      via <- c(via, k, t$via)
      p <- c(p, t$params)
    }
  }
  out <- list(params = unique(p), via = unique(via))
  memo[[nm]] <- out
  out
}

# A field's value as text: `!r` code its text, a list's elements joined by
# ", ", a map's entries "name: value"
.tdf_text <- function(v) {
  if (is.null(v)) return("")
  if (inherits(v, "tfl_unset")) return("!unset")
  if (inherits(v, "tfl_series_ref")) return(paste("!series", as.character(unlist(v$key))[1L]))
  if (inherits(v, "tfl_r")) return(paste(as.character(unclass(v)), collapse = ", "))
  if (is.list(v)) {
    s <- vapply(v, .tdf_text, "", USE.NAMES = FALSE)
    if (!is.null(names(v)) && all(nzchar(names(v)))) s <- paste0(names(v), ": ", s)
    return(paste(s, collapse = ", "))
  }
  if (is.logical(v)) v <- ifelse(v, "true", "false")
  paste(as.character(v), collapse = ", ")
}

# ---- the map filled with a report's arguments (SR1335) ------------------------

# The map `m` (a template's data fields) with `filled`, `state`, `missing`
# and `note` for `report`: the arguments as the resolver has them, softly
# (.tr_params_env(strict = FALSE)), each field's value filled with them
.tdf_filled <- function(m, template, report, study) {
  who <- "tfl_template_data_fields()"
  attr(m, "values") <- NULL
  n <- nrow(m)
  m$filled <- rep(NA_character_, n)
  m$state <- rep("error", n)
  m$missing <- I(rep(list(character()), n))
  m$note <- rep(NA_character_, n)
  if (!n) return(m)
  fail <- function(msg) {
    m$note <- rep(as.character(msg), n)
    m
  }
  pp <- tryCatch(.tr_prepare(report, template, study, who), error = function(e) conditionMessage(e))
  if (is.character(pp)) return(fail(pp))
  # (the study's ARD methods and statistics in use, as in the resolver)
  old <- .study_catalogs_use(pp$study_dir)
  if (length(old)) on.exit(.ctx_set(old), add = TRUE)
  pe <- tryCatch(.tr_params_env(pp$tpl, pp$report, pp$defs, pp$given, pp$follow, pp$raw_t, pp$torig,
                                pp$dflt_was, pp$template, who, pp$study, pp$chain_def, strict = FALSE),
                 error = function(e) conditionMessage(e))
  if (is.character(pe)) return(fail(pe))
  # (the template's values as the resolver has them -- its series' values in --
  # by the same walk as the map's)
  mt <- .tdf_map(pp$tpl)
  vals <- attr(mt, "values")
  key <- function(d) paste(d$row_id, d$field, d$item, sep = "\r")
  at <- match(key(m), key(mt))
  derive <- pp$tpl$derive
  if (!is.list(derive) || is.null(names(derive))) derive <- list()
  params <- names(pp$tpl$params)
  memo <- new.env(hash = TRUE, parent = emptyenv())
  rrows <- Filter(function(r) is.list(r) && !is.null(names(r)) && length(r[["id"]]) == 1L, pp$report$data %||% list())
  rids <- vapply(rrows, function(r) as.character(unlist(r[["id"]]))[1L], "")
  bad <- pe$problems
  # (as the resolver fills a row: a value put into R text is that text's, the derived ones as made)
  was_derived <- .tr_state$derived
  on.exit(.tr_state$derived <- was_derived, add = TRUE)
  .tr_state$derived <- names(pp$tpl$derive)
  r_keys <- c(.tr_r_keys, .tr_row_r_keys())
  for (i in seq_len(n)) {
    k <- m$field[[i]]
    rr <- rrows[match(m$row_id[[i]], rids)][[1L]]
    own <- if (!is.null(rr) && k %in% names(rr)) rr[[k]]
    adds <- k %in% c("where", "then")
    if (!is.null(own) && inherits(own, "tfl_unset")) {
      m$state[[i]] <- "unset"
      next
    }
    set <- !is.null(own) && !adds
    v <- if (set) own else if (!is.na(at[[i]])) vals[[at[[i]]]]
    if (is.null(v) && !set) {
      m$note[[i]] <- "the template has no value for this field"
      next
    }
    # (a `then` carries its owner, the template that wrote it: as written, as the rows are filled)
    if (!is.null(v) && identical(k, "then")) attr(v, "tfl_owner") <- NULL
    tr <- .tdf_trace_names(.tdf_spots(v), params, derive, memo)
    err <- intersect(c(tr$params, tr$via), names(bad))
    mis <- intersect(tr$params, pe$missing)
    if (length(err)) {
      m$note[[i]] <- as.character(bad[[err[[1L]]]])
      next
    }
    if (length(mis)) {
      m$state[[i]] <- "missing"
      m$missing[[i]] <- mis
      next
    }
    f <- tryCatch(.tdf_text(.tr_fill(v, pe$env, r = k %in% r_keys)), error = function(e) e)
    if (inherits(f, "error")) {
      m$note[[i]] <- conditionMessage(f)
      next
    }
    m$filled[[i]] <- f
    given <- length(tr$params) && any(pe$origins[tr$params] %in% "report")
    m$state[[i]] <- if (set || given || !length(tr$params)) "filled" else "default"
  }
  m
}
