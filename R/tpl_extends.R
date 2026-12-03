# A registry template's report (`template: {name: demog}`) and its one
# layer order: the cards of its style's chain in the study's one series
# (.registry_below(), R/tpl_report_fold.R) < the template's items < the
# report's own.  A study reference reads that chain's cards (P5); a
# parameter's stop value takes its `maps_to` out of the style's cards;
# every value's route is recorded once (tfl_template_routes()), and
# tfl_study_value() is the one reader of a study reference.

# Is a report's `template:` a template SPEC (a map with one `name`, not a
# figure design's preset)?
.is_tpl_spec <- function(t) {
  is.list(t) && is.character(t$name) && length(t$name) == 1L && !.fig_preset_named(t)
}

# Where a parameter's value comes from, one word (the route record's, the
# help's and the cards' one source): "own" (the report gives it), "unset"
# (`!unset`, or a reference with no value and no fallback), "fixed" (the
# template fixes it), "study:<key>" (the study standard's value),
# "fallback" (a reference's value when the study has none), "template"
# (the template's own default).  `given`: the report's value in a list
# (NULL: none); `key`: the study key a value was read from (NA: none).
.tpl_param_route <- function(p, given = NULL, key = NA_character_) {
  if (length(given)) return(if (inherits(given[[1L]], "tfl_unset")) "unset" else "own")
  if (isTRUE(p$fixed_value)) return("fixed")
  if (!is.na(key)) return(if (startsWith(key, "output.")) "own" else paste0("study:", key))
  d <- p$default
  if (inherits(d, "tfl_unset")) return("unset")
  if (is.character(p$study) && length(p$study)) return(if (is.null(d)) "unset" else "fallback")
  "template"
}

# The step a parameter acts in: "data" (a data-stage parameter), else its
# part's step when the template declares parts -- the SPEC's name, so the
# registry's part `ard` is shown `analysis` (.tpl_part_keys, canon 11-15);
# NA otherwise
.tpl_param_step <- function(t, p) {
  if (identical(p$step, "data")) return("data")
  for (part in names(.tpl_part_keys)) if (p$name %in% t$parts[[part]]) return(.tpl_part_keys[[part]])
  NA_character_
}

# A value that turns a parameter's step off (canon 1.20): `!unset`, FALSE,
# "none"
.tpl_stop_value <- function(v) {
  inherits(v, "tfl_unset") || identical(v, FALSE) || identical(v, "none")
}

# The plan arguments the parameters' stop values take out of the study's
# layers: their declared `maps_to` ("plan_blanks.where"), each with why
# ("blanks: FALSE").  A parameter the report does not give acts by its
# value as the template takes it (its default).
.tpl_step_off <- function(t, args) {
  out <- character()
  for (p in t$params) {
    if (!length(p$maps_to)) next
    v <- if (p$name %in% names(args)) args[[p$name]] else p$default
    if (!.tpl_stop_value(v)) next
    out[p$maps_to] <- sprintf("%s: %s", p$name, if (inherits(v, "tfl_unset")) "!unset" else .tpl_short(v))
  }
  out
}

# Two arguments of a verb that cannot both be in its call: the template's
# one takes the other away from the layers below it (Q9 of PLAN-5B: a
# study's plan_col_header(lines) under the template's header)
.tpl_exclusive_args <- list(plan_col_header = c("header", "lines"))

# The layers below the template's items (the style set, the files of
# `extends`), with the arguments `strip` names ("verb.arg" = why) and the
# exclusive partners of the template's arguments taken out of their content.
# An item left with no argument by it goes.  Returns the layers and
# `removed`: what was taken out of some layer ("verb.arg" = why).
.tpl_strip_lower <- function(layers, strip, tpl_items) {
  drop <- strip
  for (it in if (inherits(tpl_items, "tfl_r")) list() else tpl_items) {
    ex <- .tpl_exclusive_args[[it$fn]]
    has <- intersect(ex, names(it$args))
    for (o in setdiff(ex, has)) if (length(has)) drop[paste0(it$fn, ".", o)] <- paste0(it$fn, ": ", has[1L])
  }
  removed <- character()
  if (!length(drop)) return(list(layers = layers, removed = removed))
  verb <- sub("[.].*$", "", names(drop))
  arg <- sub("^[^.]*[.]", "", names(drop))
  layers <- lapply(layers, function(l) {
    if (inherits(l$content, "tfl_r") || !length(l$content)) return(l)
    keep <- rep(TRUE, length(l$content))
    for (j in seq_along(l$content)) {
      it <- l$content[[j]]
      hit <- which(verb == it$fn & arg %in% names(it$args))
      if (!length(hit)) next
      it$args[arg[hit]] <- NULL
      removed[names(drop)[hit]] <<- drop[hit]
      keep[j] <- length(it$args) > 0L
      l$content[[j]] <- it
    }
    l$content <- l$content[keep]
    l
  })
  list(layers = layers, removed = removed)
}

# A code SPEC's items with `!unset` for each argument taken out of the
# layers below ("verb.arg"): its layers would give it back
.tpl_unset_removed <- function(items, removed) {
  for (k in names(removed)) {
    verb <- sub("[.].*$", "", k)
    arg <- sub("^[^.]*[.]", "", k)
    at <- which(vapply(items, function(it) identical(it$fn, verb), NA))
    if (!length(at)) {
      items <- c(items, list(tfl_item(verb, stats::setNames(list(tfl_unset()), arg))))
      next
    }
    for (i in at) if (!arg %in% names(items[[i]]$args)) items[[i]]$args[[arg]] <- tfl_unset()
  }
  items
}

# The route record of a template report: one row a parameter, in the
# template's order (its `style` as the report's style, last), the
# arguments the stop values took out of the style's cards.  `prov`: the
# resolved items with their provenance.
.tpl_routes <- function(tpl, lb, output, prov = list()) {
  t <- tpl$t
  row <- function(param, step, value, route, key = NA_character_, fallback = NA_character_,
                  fixed = FALSE, reaches = NA_integer_) {
    data.frame(param = param, step = step, value = value, route = route, key = key,
               fallback = fallback, fixed = fixed, reaches = reaches, stringsAsFactors = FALSE)
  }
  ps <- Filter(function(p) !identical(p$name, "style"), t$params)
  rows <- lapply(ps, function(p) {
    keys <- if (is.character(p$study)) p$study else character()
    k <- tpl$study_keys[p$name]
    v <- if (p$name %in% names(tpl$args)) tpl$args[[p$name]] else p$default
    row(p$name, .tpl_param_step(t, p), .tpl_short(v), tpl$route[[p$name]] %||% .tpl_param_route(p),
        key = if (!is.na(k)) unname(k) else if (length(keys)) keys[1L] else NA_character_,
        fallback = if (length(keys)) .tpl_short(p$default) else NA_character_,
        fixed = isTRUE(p$fixed_value))
  })
  for (k in names(tpl$removed)) {
    rows <- c(rows, list(row(k, "content", "(none)", sprintf("removed (%s)", tpl$removed[[k]]))))
  }
  if (!is.null(t$params$style)) {
    p <- t$params$style
    rows <- c(rows, list(row("style", .tpl_param_step(t, p), lb$style_name %||% "(none)",
                             lb$style_route %||% NA_character_,
                             key = if (is.character(p$study)) p$study[1L] else NA_character_,
                             fallback = if (is.character(p$study)) .tpl_short(p$default) else NA_character_,
                             fixed = isTRUE(p$fixed_value))))
  }
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

#' Where a template report's values come from
#'
#' Where each value of a template report comes from, as the report
#' resolves ([tfl_resolve_output()]): one row a parameter of its template,
#' then the plan arguments a parameter's stop value took out of the cards
#' of the report's style, then its `style`.  The program's notes and an
#' input form's labels read this one record.
#'
#' @param output A template report ([tfl_read_output()]).
#' @param study Its study ([tfl_read_study_spec()]).
#' @return A data frame: `param`, `step` (`"data"`, `"analysis"`, `"content"`;
#'   `NA` when the template does not say), `value` (a short text), `route`
#'   (`"own"`, `"study:<key>"`, `"fallback"`, `"template"`, `"fixed"`,
#'   `"unset"` or `"removed (<param>: <value>)"`), `key` (its reference to
#'   the study standard, the key read when one was), `fallback` (the value
#'   when the study has none), `fixed` (`TRUE`: the template fixes it) and
#'   `reaches` (`NA`; kept for the column's readers).
#' @examples
#' d <- system.file("extdata", "spec-yaml", package = "tflspec")
#' s <- tfl_read_study_spec(d)
#' o <- tfl_output("T-9", "table", common = list(population = "SAF"),
#'                 template = list(name = "demog", args = list(by = "TRT01A", continuous = "AGE")))
#' r <- tfl_template_routes(o, s)
#' r[r$route != "template", c("param", "value", "route")]
#' @export
tfl_template_routes <- function(output, study) {
  fn <- "tfl_template_routes()"
  if (!inherits(output, "tfl_output")) .ard_stop(sprintf("%s: `output` is a tfl_output.", fn))
  if (!inherits(study, "tfl_study_spec")) .ard_stop(sprintf("%s: `study` is a tfl_study_spec.", fn))
  if (is.null(.tpl_spec_of(output))) {
    .ard_stop(sprintf("%s: %s is not a template report (no `template: {name, args}`).", fn, output$id))
  }
  attr(tfl_resolve_output(output, study), "template")$routes
}

#' A study standard's value
#'
#' A study standard's value, as a template's reference to it reads it
#' ([tfl_param()]`(study = )`): the one reader of the study standard.
#'
#' @param study The study ([tfl_read_study_spec()]).
#' @param key A study-standard key (`<verb>.<argument>[.<name>]`,
#'   `settings.<name>`, `figure_style.<...>`); several are read in order.
#' @param output The report: the cards of its style's chain are read (a
#'   registry template's report: the style of the study's one series it
#'   names, else `standard_<kind>`); `NULL`: `standard_table` of the
#'   study's one series.
#' @return A list: `value` (`NULL` when the study has none), `key` (the
#'   key read, `NA` none) and `from` (the layer it came from: `"defaults"`,
#'   `"pattern:<name>"`, `"style:<name>"`, `"settings"`, `"figure_style"`;
#'   `NA` none).
#' @examples
#' s <- tfl_read_study_spec(system.file("extdata", "spec-yaml", package = "tflspec"))
#' tfl_study_value(s, "plan_cells.continuous")$from
#' @export
tfl_study_value <- function(study, key, output = NULL) {
  fn <- "tfl_study_value()"
  if (!inherits(study, "tfl_study_spec")) .ard_stop(sprintf("%s: `study` is a tfl_study_spec.", fn))
  if (!is.character(key) || !length(key) || anyNA(key)) {
    .ard_stop(sprintf("%s: `key` is a study-standard key (\"plan_cells.continuous\"), or several.", fn))
  }
  if (!is.null(output) && !inherits(output, "tfl_output")) {
    .ard_stop(sprintf("%s: `output` is a tfl_output, or NULL.", fn))
  }
  rng <- .tpl_ref_range(output, study)
  for (k in key) {
    v <- .tpl_study_read1(k, output, study, rng$content)
    if (!is.null(v)) return(list(value = v, key = k, from = .tpl_ref_from(k, rng)))
  }
  list(value = NULL, key = NA_character_, from = NA_character_)
}

# The range a report's references read (.tpl_study_read(), P5): `content`,
# the folded cards of the report's style chain (.registry_below(); a series
# template's report, its template's chain), and `layers`, that one layer.
# No report: `standard_table` of the study's one series.
.tpl_ref_range <- function(output, study) {
  if (is.null(output)) {
    sb <- .series_style_below(study, paste0(.report_fold_series(study), "/standard_table"), "table")
    layers <- list(sb$content)
  } else {
    ts <- .tpl_spec_of(output)
    if (!is.null(ts) && .tpl_is_file_name(ts$name)) {
      layers <- list(.series_style_below(study, ts$name, output$kind %||% "table", output$id)$content)
    } else {
      layers <- list(.registry_below(output, study)$range)
    }
  }
  layers <- Filter(function(x) !inherits(x, "tfl_r"), layers)
  acc <- list()
  for (x in rev(layers)) acc <- .merge_content(acc, x)
  list(content = acc, layers = layers)
}

# The layer a key's value was read from: the nearest layer with the verb's
# argument (its items' `from`), or the key's root for the study's other parts
.tpl_ref_from <- function(key, rng) {
  root <- sub("[.].*$", "", key)
  if (root %in% c("settings", "figure_style", "km", "output")) return(root)
  if (is.null(rng)) return("defaults")
  path <- strsplit(sub("^[^.]*[.]", "", key), ".", fixed = TRUE)[[1L]]
  has <- function(x) {
    for (k in path) {
      if (!is.list(x) || !k %in% names(x)) return(FALSE)
      x <- x[[k]]
    }
    TRUE
  }
  for (l in rng$layers) for (it in l) {
    if (identical(it$fn, root) && has(it$args)) return(it$from %||% "own")
  }
  NA_character_
}
