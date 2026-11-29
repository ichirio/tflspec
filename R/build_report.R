#' Build a report in the session, from its SPEC and data in memory
#'
#' One report made from its SPEC (a template SPEC or a code SPEC) and the
#' datasets in memory, with no study folder and no home: the data step, the
#' ARD, the content, as [tfl_run_output()] makes them from a study's files
#' (PRINCIPLES 1.43: tflspec builds a report in process).  Nothing is
#' written unless `file` is given.
#'
#' Each dataset the report reads (`ADSL`, `ADAE`) is the element of `data`
#' of that name, taken as a study's program takes a file it reads: its
#' blanks as `NA` and, under a `study`, the levels its ADaM metadata gives.
#' A dataset the report reads that `data` has not got stops, naming it.
#'
#' No study is a study with no keys: a template parameter that reads a
#' study key (`!study {key: K, fallback: V}`, `settings.style`) takes its
#' default, as in a study that has not got the key, and one with no
#' default (`!study K`) stops, naming the key.  An analysis set always
#' stops (`population`, the template's set parameter or its series
#' default, an analysis's or a data row's `population`: the study's
#' spec/data.yml `populations:`), naming the report's key and the set.
#' Give the subjects as the data (`data$ADSL` of the analysis set alone)
#' and `population: !unset`, or give a `study`.
#'
#' @param spec The report: a [tfl_output()], or its YAML file
#'   ([tfl_read_output()]).
#' @param data The datasets, a named list of data frames (`list(ADSL = adsl,
#'   ADAE = adae)`); the names are the datasets', in any case.
#' @param study `NULL` (default): no study.  Or a study's spec
#'   ([tfl_read_study_spec()]): its analysis sets, settings, code lists,
#'   styles and ADaM metadata are used, and its datasets are `data`'s (its
#'   files are not read; nor are its other reports).
#' @param series_dir With no `study`: folders to look for the report's
#'   template series in, before the option `tflspec.series_dir` and
#'   tflspec's own ([tfl_series_list()]); `NULL` (default): those only.
#'   A study reads its own copy of a series (spec/series), as it does in
#'   its folder.
#' @param file `NULL` (default): nothing is written, the content is
#'   returned.  A path: the report's RTF is written there.
#' @return With `file = NULL`, the report's content: a table's or a
#'   listing's plan, a figure's plot (a report with `contents:`, a named
#'   list of them); a table's has its ARD as the attribute `"ard"`.  With a
#'   `file`, its path, invisibly.
#' @seealso [tfl_run_output()] (the same from a study's files).
#' @examples
#' \donttest{
#' if (requireNamespace("cards", quietly = TRUE)) {
#'   o <- tfl_output("T-DM", "table", label = "Demographics",
#'                   template = list(name = "tflspec_v1/tflspec_summary",
#'                                   args = list(population = tfl_unset(), by = "TRT01A",
#'                                               continuous = "AGE", categorical = "SEX")))
#'   saf <- adsl[adsl$SAFFL == "Y", ]
#'   p <- tfl_build_report(o, data = list(ADSL = saf))
#'   class(p)
#' }
#' }
#' @export
tfl_build_report <- function(spec, data, study = NULL, series_dir = NULL, file = NULL) {
  fn <- "tfl_build_report()"
  if (is.character(spec) && length(spec) == 1L && !is.na(spec)) spec <- tfl_read_output(spec)
  if (!inherits(spec, "tfl_output")) {
    .ard_stop(sprintf("%s: `spec` is a report, tfl_output() or its YAML file; got %s.", fn, .what(spec)))
  }
  data <- .build_report_data(data, fn)
  if (!is.null(study) && !inherits(study, "tfl_study_spec")) {
    .ard_stop(sprintf("%s: `study` is NULL or a study's spec, tfl_read_study_spec(); got %s.",
                      fn, .what(study)))
  }
  if (!is.null(series_dir) && (!is.character(series_dir) || anyNA(series_dir))) {
    .ard_stop(sprintf("%s: `series_dir` is NULL or folders (a character vector).", fn))
  }
  if (!is.null(file) && (!is.character(file) || length(file) != 1L || is.na(file) || !nzchar(file))) {
    .ard_stop(sprintf("%s: `file` is NULL or one path.", fn))
  }
  old <- options(tflspec.series_dir = c(series_dir, getOption("tflspec.series_dir")))
  on.exit(options(old), add = TRUE)
  st <- .memory_study(study, data, spec)
  if (is.null(study)) .build_report_no_study(spec, st, fn)
  # the datasets, for the reads of this call (one call inside another keeps
  # the outer's when it is done)
  was <- .memory$data
  .memory$data <- data
  on.exit(.memory$data <- was, add = TRUE)
  old_r <- .study_rounding_option(st)
  on.exit(options(old_r), add = TRUE)
  content <- .output_build_content(spec, st, keep_ard = TRUE)
  if (is.null(file)) return(content)
  attr(content, "ard") <- NULL
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  suppressMessages(rtfreporter::generate_rtfreport(tfl_report(spec, content = content, study = st),
                                                   file, overwrite = TRUE))
  invisible(normalizePath(file, winslash = "/", mustWork = FALSE))
}

# `data` as the call's datasets: a named list of data frames, by the
# datasets' names in upper case
.build_report_data <- function(data, fn) {
  ok <- is.list(data) && !is.data.frame(data) && length(data) &&
    !is.null(names(data)) && all(nzchar(names(data))) &&
    all(vapply(data, is.data.frame, NA))
  if (!ok) {
    .ard_stop(sprintf("%s: `data` is a named list of data frames, list(ADSL = adsl, ADAE = adae).", fn))
  }
  names(data) <- toupper(names(data))
  if (anyDuplicated(names(data))) {
    .ard_stop(sprintf("%s: `data` names %s twice.", fn, names(data)[anyDuplicated(names(data))]))
  }
  data
}

# The datasets of a tfl_build_report() call, while it runs: what a read of
# a dataset at a memory path gives (.reader(), .ai_read_dataset())
.memory <- new.env(parent = emptyenv())
.memory_prefix <- "memory:"

.is_memory_path <- function(path) {
  is.character(path) && length(path) == 1L && !is.na(path) && startsWith(path, .memory_prefix)
}

# A study dataset's path from the folder `dir`: a path in memory or an
# absolute one as it is, any other under `dir`
.study_data_path <- function(path, dir) {
  if (.is_memory_path(path) || grepl("^([A-Za-z]:)?[/\\\\]", path)) path else file.path(dir, path)
}

# The analysis sets a report's sheets name (`population_id`, in any of
# them), each named by its sheet ("analyses", "listings")
.sheets_population_ids <- function(x, where = NULL) {
  if (is.data.frame(x)) {
    p <- if (!is.null(x$population_id)) unique(stats::na.omit(as.character(x$population_id)))
    p <- p[nzchar(p)]
    return(stats::setNames(as.list(p), rep(where %||% "", length(p))))
  }
  if (!is.list(x)) return(list())
  unlist(lapply(names(x) %||% rep("", length(x)), function(n)
    .sheets_population_ids(x[[n]], if (nzchar(n)) n else where)), recursive = FALSE) %||% list()
}

# A dataset of the call's `data`, by name (the code a memory path reads with)
.memory_dataset <- function(name) {
  d <- .memory$data[[toupper(name)]]
  if (is.null(d)) {
    .ard_stop(sprintf("tfl_build_report(): the report reads %s, which `data` has not got (it has %s).",
                      toupper(name), paste(names(.memory$data), collapse = ", ")))
  }
  d
}

# The study a tfl_build_report() call builds the report in: `study` (or an
# empty one, no folder) whose datasets are `data`'s, each at its memory
# path, and whose one report is `spec` -- nothing read from a folder for the
# ARD definition or the code lists (.study_outputs())
.memory_study <- function(study, data, spec) {
  st <- study %||% structure(list(
    study = list(), data = list(),
    defaults = .layer_from_list(list(), "defaults"),
    codelists = .study_codelists_read(NULL),
    adam_meta = .adam_meta_read(NULL, "tfl_build_report()"),
    styles = list(), figure_style = list(), toc = list(), options = list(), dir = NULL),
    class = "tfl_study_spec")
  # (each of the study's datasets at its memory path, those `data` has not
  # got too: a read of one stops, naming it, .memory_dataset())
  keep <- lapply(st$data$datasets %||% list(), function(z) {
    z$path <- paste0(.memory_prefix, toupper(as.character(z$dataset %||% NA_character_)[1L]))
    z
  })
  given <- toupper(vapply(keep, function(z) as.character(z$dataset %||% NA_character_)[1L], ""))
  more <- lapply(setdiff(names(data), given), function(nm) list(dataset = nm, path = paste0(.memory_prefix, nm)))
  st$data$datasets <- c(keep, more)
  st$outputs <- stats::setNames(list(spec), spec$id)
  st
}

# A study's reports: those in memory (a tfl_build_report() call's), else
# those of its folder
.study_outputs <- function(study, skip_bad = TRUE) {
  if (!is.null(study$outputs)) return(study$outputs)
  tfl_read_outputs(study$dir, skip_bad = skip_bad)
}

# With no study: what only a study gives stops, naming the report's key --
# an analysis set (the report's, an analysis's or a data row's), a template
# parameter that is a study key with no default
.build_report_no_study <- function(spec, st, fn) {
  id <- spec$id
  why <- "give the subjects as the data and `population: !unset`, or give `study`"
  ts <- .tpl_spec_of(spec)
  # (a series template's `!study` is resolved as in a study with no keys,
  # tfl_template_resolve(); a catalog template's study keys are its params')
  if (!is.null(ts) && !grepl("/", ts$name, fixed = TRUE)) {
    t <- .tpl_get(ts$name, sprintf("%s: %s: template:", fn, id))
    for (p in t$params) {
      if (is.null(p$study) || !is.null(p$default) || p$name %in% names(ts$args)) next
      .ard_stop(sprintf("%s: %s: template %s's %s is the study's %s, and there is no study: give it in `template: args:`, or give `study`.",
                        fn, id, ts$name, sQuote(p$name, FALSE), paste(p$study, collapse = " or ")))
    }
  }
  sp <- if (!is.null(ts)) .tpl_set_param(ts$name) else NA_character_
  # (the template's set unset, `population: !unset`: no set, not its default)
  unset <- !is.na(sp) && inherits(ts$args[[sp]], "tfl_unset")
  pop <- if (unset) NA_character_ else .report_set(spec, NULL)
  if (!is.na(pop)) {
    key <- if (!is.na(sp)) sprintf("template: args: %s", sp) else "population"
    .ard_stop(sprintf("%s: %s: the analysis set %s (%s) is the study's (spec/data.yml populations:), and there is no study: %s.",
                      fn, id, pop, key, why))
  }
  # (an analysis's, a data row's or a part's records' own set: any
  # `population_id` of the report's definition, every sheet)
  sets <- .sheets_population_ids(tfl_sheets_from_spec(st, st$outputs, templates = "expand"))
  if (length(sets)) {
    .ard_stop(sprintf("%s: %s: the analysis set %s (population, %s) is the study's (spec/data.yml populations:), and there is no study: %s.",
                      fn, id, sets[[1L]], names(sets)[1L], why))
  }
  invisible()
}
