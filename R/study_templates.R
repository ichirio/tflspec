# A study's own copy of the templates it uses (canon 2026-11-19).
#
#   <study>/spec/series/<series>/series.yml            a whole copy; the study
#                                                       changes values: here
#   <study>/spec/series/<series>/templates/<name>.yml  a whole copy of each
#                                                       template the reports use
#
# tflspec only reads the copy's layout.  Making the copy (and keeping its
# copied.yml) is tflplanner's work: tflplanner::tfl_copy_templates().  When a
# study is given, a series is read only from its copy (tfl_template_resolve()).

# The folder of a study's copied series: <study>/spec/series (a spec folder
# given as the study, with defaults.yml or outputs/ in it: its series/)
.study_series_root <- function(study_dir) {
  spec <- file.path(study_dir, "spec")
  if (!dir.exists(spec) && (file.exists(file.path(study_dir, "defaults.yml")) ||
                            dir.exists(file.path(study_dir, "outputs")))) {
    spec <- study_dir
  }
  file.path(spec, "series")
}

.study_check_dir <- function(study_dir, fn) {
  if (!is.character(study_dir) || length(study_dir) != 1L || is.na(study_dir) ||
      !dir.exists(study_dir)) {
    stop(fn, ": no study folder ", paste(as.character(study_dir), collapse = ", "), ".",
         call. = FALSE)
  }
  normalizePath(study_dir, winslash = "/", mustWork = TRUE)
}

# the next step for a template the study has not copied
.study_copy_hint <- function(study_dir, id) {
  sprintf("tflplanner::tfl_copy_templates(\"%s\", \"%s\")", study_dir, id)
}

# The series and templates a study has copied (internal; the study-folder
# reader moves to tflplanner, tflspec#1047 step 3): the templates in the
# study's own copy of its series
# (`<study_dir>/spec/series/<series>/templates/<name>.yml`, made by
# tflplanner::tfl_copy_templates()), its templates copied under a new name too.
# A series folder without a `series.yml` is not a copied series and is left
# out.  A data frame, one row a template, by series and template --
# `series`, `template`, `label` (`NA` when none), `kind` (its `kind:`, else
# a `figure:` key a "figure", a `style:` line naming a listing style a
# "listing", else a "table") and `file` (the study's copy); no rows when
# the study has copied none.
.series_templates <- function(study_dir) {
  fn <- ".series_templates()"
  study_dir <- .study_check_dir(study_dir, fn)
  root <- .study_series_root(study_dir)
  series <- if (dir.exists(root)) sort(list.dirs(root, full.names = FALSE, recursive = FALSE)) else character()
  series <- series[grepl(.series_name_re, series) & file.exists(file.path(root, series, "series.yml"))]
  rows <- list()
  for (s in series) {
    tpl <- sort(sub("[.]yml$", "", list.files(file.path(root, s, "templates"), "[.]yml$")))
    for (t in tpl) {
      f <- file.path(root, s, "templates", paste0(t, ".yml"))
      h <- .study_tpl_head(f)
      rows[[length(rows) + 1L]] <- data.frame(
        series = s, template = t, label = h$label,
        kind = h$kind, file = normalizePath(f, winslash = "/", mustWork = TRUE),
        stringsAsFactors = FALSE)
    }
  }
  if (length(rows)) return(do.call(rbind, rows))
  data.frame(series = character(), template = character(), label = character(),
             kind = character(), file = character(), stringsAsFactors = FALSE)
}

# A template file's label and kind: `kind:`, else a `figure:` key a figure,
# a `style:` line naming a listing style a listing, else a table.  A file
# that cannot be read: no label, its kind by its lines.
.study_tpl_head <- function(f) {
  lines <- readLines(f, warn = FALSE, encoding = "UTF-8")
  y <- tryCatch(.series_read_yaml(f), error = function(e) NULL)
  if (!is.list(y)) y <- list()
  one <- function(v) if (is.character(v) && length(v) == 1L && !is.na(v) && nzchar(v)) v else NA_character_
  kind <- one(y[["kind"]])
  if (is.na(kind)) {
    kind <- if (!is.null(y[["figure"]]) || any(grepl("^figure:", lines))) "figure" else
      if (any(grepl("^style:.*listing", lines))) "listing" else "table"
  }
  list(label = one(y[["label"]]), kind = kind)
}
