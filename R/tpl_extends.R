# A study reference reads the cards of a report's style chain in the
# study's series (P5); tfl_study_value() is the one reader of a study
# reference.

# Is a report's `template:` a template SPEC (a map with one `name`, not a
# figure design's preset)?
.is_tpl_spec <- function(t) {
  is.list(t) && is.character(t$name) && length(t$name) == 1L && !.fig_preset_named(t)
}

#' A study standard's value
#'
#' A study standard's value, as a template's reference to it reads it
#' (a parameter's `study:`): the one reader of the study standard.
#'
#' @param study The study ([tfl_read_study_spec()]).
#' @param key A study-standard key (`<verb>.<argument>[.<name>]`,
#'   `settings.<name>`, `figure_style.<...>`); several are read in order.
#' @param output The report: the cards of its style's chain are read;
#'   `NULL`: `style_table` of the study's one series.
#' @return A list: `value` (`NULL` when the study has none), `key` (the
#'   key read, `NA` none) and `from` (the layer it came from: `"defaults"`
#'   for the series' look cards (its kind's), `"style:<name>"` for another
#'   definition on the chain, `"settings"`, `"figure_style"`; `NA` none).
#' @examples
#' s <- tfl_read_study_spec(system.file("extdata", "spec-yaml", package = "tflspec"))
#' tfl_study_value(s, "plan_cells.categorical")$from
#' @keywords internal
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
# the folded cards of the report's style chain (a series
# template's report: the chain of the style its template extends -- not the
# template's own cards, whose "{name}" spots are its params' -- or its
# template's chain when it extends none), and `layers`, that one layer.
# No report: `style_table` of the study's series.
.tpl_ref_range <- function(output, study) {
  if (is.null(output)) {
    sb <- .series_style_below(study, paste0(.report_fold_series(study, fn = "a reference with no report"), "/", .kind_style("table")), "table")
    layers <- list(sb$content)
  } else {
    ts <- .tpl_spec_of(output)
    if (!is.null(ts) && .tpl_is_file_name(ts$name)) {
      series <- sub("/.*$", "", ts$name)
      st <- tryCatch(attr(.tpl_def(ts$name, .report_fold_dir(study, series)), "style"),
                     error = function(e) NULL)
      nm <- if (is.character(st) && length(st) == 1L && !is.na(st)) paste0(series, "/", st) else ts$name
      layers <- list(.series_style_below(study, nm, output$kind %||% "table", output$id)$content)
    } else {
      .report_not_series_stop(output, ts$name %||% "?", ".tpl_ref_range()")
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
