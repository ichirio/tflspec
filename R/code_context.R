# One context for making a program's text (tflspec#910, G5-1a).
#
# A program's text is a function of values, never of a session.  The code
# makers read a few options as they write (the study's folders and the
# packages its setup attaches, whether its setup sets the rounding, where
# the template series are, the figure style, the pipe ...).  The study's
# program generator therefore sets every one of them from its own
# arguments, and unsets the rest, while it makes the text, and puts them
# back as they were afterwards (after an error too): what a session has set
# (an app, a user's .Rprofile, an earlier run) never reaches the text, and
# neither does a home: the template series are the context's folders and
# tflspec's own (G5-1b).

# The options a maker reads, by the name a context gives them
.code_context_options <- c(
  # the study: its folders' variables, the packages its setup attaches,
  # whether its setup sets the rounding and reads the data
  paths = "tflspec.paths", attached = "tflspec.attached",
  study_setup = "tflspec.study_setup",
  # the company's inputs: the template series' folder, the figure style,
  # the ARD catalogs
  series_dir = "tflspec.series_dir", fig_style = "tflspec.fig_style",
  ard_methods = "tflspec.ard_methods", ard_statistics = "tflspec.ard_statistics",
  ard_args = "tflspec.ard_args",
  # how the code is written: the pipe, the ggplot2 it targets, the font size
  # a figure's page size is measured in, where the reports' SPEC files are
  ard_pipe = "rtfreporter.ard_pipe", ggplot2_version = "tflspec.ggplot2_version",
  font_size_half_points = "rtfreporter.font_size_half_points",
  outputs_dir = "tflspec.outputs_dir",
  # the functions of a report's template's series (tflspec#1096): set per
  # report by .with_series_fns(), read by tfl_schema()
  series_fns = "tflspec.series_fns",
  # the environment that holds them defined, for a run in the session: set
  # by tfl_content_run(), read by .spec_fun()
  series_env = "tflspec.series_env")

# the context's options that only shape the code's text, not what a read of
# the sheets gives (the sheets' memo leaves them out of its key)
.code_context_text_only <- c("paths", "attached")

# What tflspec hands itself while it makes code -- its own in-memory run
# (code with plain `pkg::` names), the packages a program's own code
# attaches -- is no option: a session cannot set it.  It is kept here,
# set by .ctx_set() and read by .ctx() like the options, and unset in a
# code context.
.code_internal <- c("plain_ns", "user_attached", "once")
.code_internal_state <- new.env(parent = emptyenv())

# Every option a maker reads, by its name: the context's and the ones read
# outside it today (a figure made inside a program; the company's ARD
# function catalogs).  One accessor reads them (.ctx()) and one sets them
# for a while (.ctx_set()), so where they live is one place (#1179 E2).
.code_options <- c(.code_context_options,
  fig_in_program = "tflspec.fig_in_program", ard_functions = "tflspec.ard_functions",
  ard_passed_args = "tflspec.ard_passed_args", ard_model_args = "tflspec.ard_model_args")

# The value of a code option by its name (.code_options, or tflspec's own
# hand-off, .code_internal), `default` when unset
.ctx <- function(name, default = NULL) {
  if (name %in% .code_internal) {
    return(if (exists(name, envir = .code_internal_state, inherits = FALSE)) {
      get(name, envir = .code_internal_state, inherits = FALSE)
    } else default)
  }
  getOption(.code_options[[name]], default)
}

# the hand-off's values by name (NULL: unset); the values they had
.ctx_internal_set <- function(values) {
  old <- lapply(stats::setNames(names(values), names(values)), function(k) .ctx(k))
  for (k in names(values)) {
    if (is.null(values[[k]])) {
      if (exists(k, envir = .code_internal_state, inherits = FALSE)) rm(list = k, envir = .code_internal_state)
    } else {
      assign(k, values[[k]], envir = .code_internal_state)
    }
  }
  old
}

# Set code options by name (a named list; NULL unsets one); the values they
# had, by the same names, for .ctx_set(old) afterwards
.ctx_set <- function(values) {
  nm <- names(values)
  if (!length(values) || is.null(nm) || !all(nm %in% c(names(.code_options), .code_internal))) {
    stop(".ctx_set(): `values` names only ",
         paste(c(names(.code_options), .code_internal), collapse = ", "), ".", call. = FALSE)
  }
  int <- nm %in% .code_internal
  old_int <- .ctx_internal_set(values[int])
  opt <- values[!int]
  old <- if (length(opt)) options(stats::setNames(opt, unname(.code_options[names(opt)]))) else list()
  old_opt <- stats::setNames(unname(old[unname(.code_options[names(opt)])]), names(opt))
  invisible(c(old_int, old_opt)[nm])
}

# base R's options a maker's format() reads: R's defaults
.code_context_base <- list(digits = 7L, scipen = 0L, OutDec = ".")

# `expr` evaluated with the options of `context` (a named list, names from
# .code_context_options; a value NULL or left out: the option unset) and
# base R's defaults; the options as they were afterwards
.with_code_context <- function(expr, context = list()) {
  nm <- names(context)
  if (length(context) && (is.null(nm) || !all(nm %in% names(.code_context_options)))) {
    stop(".with_code_context(): `context` names only ",
         paste(names(.code_context_options), collapse = ", "), ".", call. = FALSE)
  }
  set <- rep(list(NULL), length(.code_context_options))
  names(set) <- unname(.code_context_options)
  for (k in nm) set[.code_context_options[[k]]] <- list(context[[k]])
  old <- options(c(set, .code_context_base))
  on.exit(options(old), add = TRUE)
  # (tflspec's own hand-off: unset, as the context's options)
  old_int <- .ctx_internal_set(stats::setNames(rep(list(NULL), length(.code_internal)), .code_internal))
  on.exit(.ctx_internal_set(old_int), add = TRUE)
  expr
}
