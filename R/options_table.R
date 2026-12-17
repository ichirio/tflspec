# The options tflspec reads, in one table (tflspec#1179 E2).
#
# An option is a hidden input of the code makers: set around a call, read
# deep inside it.  This table is the one list of them -- name, what it
# means, its default when unset, and where it is documented (the table in
# ?tflspec_code_options is the same list; a test keeps the three in step
# with the code).  The options a code-context carries
# (.code_context_options, R/code_context.R) are the rows with `context`
# TRUE.  A default the code needs as a value is read from `default`, not
# written at the reader.
#
#   owner:   whose option it is (tflspec, rtfreporter, cards, tflplanner)
#   context: TRUE when .with_code_context() sets or unsets it
#   default: the value when the option is unset (a list column; NULL: the
#            option unset has no value of its own, `default_text` says
#            what the code does then)
.tflspec_options <- local({
  o <- function(option, owner, context, default, default_text, what) {
    data.frame(option = option, owner = owner, context = context,
               default = I(list(default)), default_text = default_text,
               what = what, stringsAsFactors = FALSE)
  }
  rbind(
    o("tflspec.paths", "tflspec", TRUE, NULL, "unset: literal paths",
      "Variables for the study's folders, so a path is written through one."),
    o("tflspec.attached", "tflspec", TRUE, NULL, "unset: `pkg::` on every call",
      "Packages the study's setup attaches; their calls lose the `pkg::`."),
    o("tflspec.study_setup", "tflspec", TRUE, NULL, "unset (FALSE): each program sets and reads its own",
      "The study's setup file sets the rounding and reads the data."),
    o("tflspec.series_dir", "tflspec", TRUE, NULL, "unset: no extra series folder",
      "Folders searched for template series before the packages' and tflspec's own; a study reads a series it has no copy of there."),
    o("tflspec.series_copy_only", "tflspec", FALSE, FALSE, "`FALSE`",
      "`TRUE`: a study does not read a series from `tflspec.series_dir`, only from its copy or the folder given with it (tflplanner sets it)."),
    o("tflspec.series_packages", "tflspec", FALSE, NULL, "unset: no company package",
      "Company packages whose `inst/series` is searched; a package adds itself in `.onLoad()`."),
    o("tflspec.series_fns", "tflspec", TRUE, NULL, "unset: no series functions",
      "The functions of a report's template series; set per report, read by `tfl_schema()`."),
    o("tflspec.fig_style", "tflspec", TRUE, NULL, "unset: the built-in figure style",
      "The company's figure style (`tfl_read_fig_style()`)."),
    o("tflspec.ard_methods", "tflspec", TRUE, NULL, "unset: the built-in ARD methods",
      "The company's ARD methods, on top of the built-in ones."),
    o("tflspec.ard_statistics", "tflspec", TRUE, NULL, "unset: the built-in ARD statistics",
      "The company's ARD statistics, on top of the built-in ones."),
    o("tflspec.ard_args", "tflspec", TRUE, NULL, "unset: the built-in argument catalog",
      "The company's hints for ARD function arguments."),
    o("tflspec.ard_functions", "tflspec", FALSE, NULL, "unset: the built-in function catalog",
      "The company's rows of the ARD function catalog."),
    o("tflspec.ard_passed_args", "tflspec", FALSE, NULL, "unset: the built-in passed-argument catalog",
      "The company's rows of the passed-argument catalog."),
    o("tflspec.ard_model_args", "tflspec", FALSE, NULL, "unset: the built-in model-argument catalog",
      "The company's rows of the model-argument catalog."),
    o("tflspec.ard_sources", "tflspec", FALSE, NULL, "unset: no source files recorded",
      "The setup files an ARD is built with (written by the study's setup, read by `save_ard()`)."),
    o("tflspec.ggplot2_version", "tflspec", TRUE, NULL, "unset: the installed ggplot2's major.minor",
      "The ggplot2 version the figure code targets."),
    o("tflspec.outputs_dir", "tflspec", TRUE, NULL, "unset: `spec/outputs`",
      "The folder of the report files, relative to the study folder (the AI drafts)."),
    o("tflspec.data_expr", "tflspec", TRUE, "{ds}", "`{ds}`",
      "The dataset expression in quick figure code (`{ds}`, `{DS}`)."),
    o("tflspec.fig_path", "tflspec", TRUE, NULL, "unset: the quick figures' default `fig_path`",
      "Where quick figure code saves a plot (`{plot_id}`)."),
    o("tflspec.plain_ns", "tflspec", TRUE, NULL, "unset (FALSE)",
      "Internal: tflspec's own in-memory run, code with plain `pkg::` names."),
    o("tflspec.user_attached", "tflspec", TRUE, NULL, "unset",
      "Internal: the packages a program's own code attaches, set while code is made."),
    o("tflspec.fig_in_program", "tflspec", FALSE, NULL, "unset (FALSE)",
      "Internal: a figure's code is made as part of a program."),
    o("rtfreporter.ard_pipe", "rtfreporter", TRUE, "|>", "`|>`",
      "The pipe the generated ARD code is written with (`%>%`, `|>`, `rstudio`)."),
    o("rtfreporter.font_size_half_points", "rtfreporter", TRUE, 18, "18",
      "The font size a figure's page size is measured in."),
    o("rtfreporter.font", "rtfreporter", FALSE, NULL, "unset: rtfreporter's default font",
      "The report font; the study's setup code sets it from the page sheet (`.page_options`)."),
    o("rtfreporter.font_lang", "rtfreporter", FALSE, NULL, "unset",
      "The language of each font slot; the study's setup code sets it from the page sheet."),
    o("rtfreporter.rounding", "rtfreporter", FALSE, NULL, "unset",
      "The study's rounding; the study's setup code sets it."),
    o("cards.round_type", "cards", FALSE, NULL, "unset",
      "The rounding of cards; the study's setup code sets it."),
    o("tflplanner.run", "tflplanner", FALSE, NULL, "unset: a program always runs",
      "Set by tflplanner for a run; the free-code section of a setup program runs once per run.")
  )
})

# The default of an option, by name: the value the code uses when the
# option is unset
.option_default <- function(option) {
  i <- match(option, .tflspec_options$option)
  if (is.na(i)) stop("no such option: ", option, call. = FALSE)
  .tflspec_options$default[[i]]
}

# The option's value, else its default
.option_get <- function(option) getOption(option) %||% .option_default(option)
