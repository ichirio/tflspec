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
  series_env = "tflspec.series_env",
  # (never a maker's input: tflspec's own in-memory runs set these, or a
  # read of a template file for a moment)
  plain_ns = "tflspec.plain_ns", user_attached = "tflspec.user_attached")

# the context's options that only shape the code's text, not what a read of
# the sheets gives (the sheets' memo leaves them out of its key)
.code_context_text_only <- c("paths", "attached", "plain_ns", "user_attached")

# Every option a maker reads, by its name: the context's and the ones read
# outside it today (a figure made inside a program; the company's ARD
# function catalogs).  One accessor reads them (.ctx()) and one sets them
# for a while (.ctx_set()), so where they live is one place (#1179 E2).
.code_options <- c(.code_context_options,
  fig_in_program = "tflspec.fig_in_program", ard_functions = "tflspec.ard_functions",
  ard_passed_args = "tflspec.ard_passed_args", ard_model_args = "tflspec.ard_model_args")

# The value of a code option by its name (.code_options), `default` when unset
.ctx <- function(name, default = NULL) {
  getOption(.code_options[[name]], default)
}

# Set code options by name (a named list; NULL unsets one); the values they
# had, by the same names, for .ctx_set(old) afterwards
.ctx_set <- function(values) {
  nm <- names(values)
  if (!length(values) || is.null(nm) || !all(nm %in% names(.code_options))) {
    stop(".ctx_set(): `values` names only ", paste(names(.code_options), collapse = ", "), ".",
         call. = FALSE)
  }
  old <- options(stats::setNames(values, unname(.code_options[nm])))
  invisible(stats::setNames(unname(old[unname(.code_options[nm])]), nm))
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
  expr
}
