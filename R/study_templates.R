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
  spec <- file.path(study_dir, tfl_study_layout()[["spec"]])
  if (!dir.exists(spec) && (file.exists(file.path(study_dir, .study_file("defaults"))) ||
                            dir.exists(file.path(study_dir, .study_file("outputs"))))) {
    spec <- study_dir
  }
  file.path(spec, .study_file("series"))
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
  sprintf("tflplanner::tfl_copy_templates(%s, %s)", q(study_dir), q(id))
}

# the next step for a series the study copied before this tflspec (its copy
# lacks files the series now has): copy the series again; the files the study
# has already are kept.  `template`: one definition whose own file is old (its
# keys): the others copied with it are as old, so every one the study has not
# changed is copied again, the files as they were kept in spec/.backup/.
.study_series_copy_hint <- function(study_dir, series, template = NULL) {
  call <- if (is.null(template)) {
    sprintf("tflplanner::tfl_copy_templates(%s, series = %s)", q(study_dir), q(series))
  } else {
    # (one call: an old copy is old in many files, and one a run stops at the next)
    sprintf(paste0("with(tflplanner::tfl_template_status(%1$s), tflplanner::tfl_recopy_templates(%1$s, ",
                   "paste0(series, \"/\", template)[status == \"source_changed\"])) ",
                   "(every template the study has not changed; %2$s alone: tflplanner::tfl_recopy_templates(%1$s, %3$s))"),
            q(study_dir), template, q(paste0(series, "/", template)))
  }
  sprintf("the study's copy of series %s is older than this tflspec: copy the series again with %s",
          series, call)
}

# The series and templates a study has copied (internal; the study-folder
# reader moves to tflplanner, tflspec#1047 step 3): the templates in the
# study's own copy of its series
# (`<study_dir>/spec/series/<series>/templates/<name>.yml`, made by
# tflplanner::tfl_copy_templates()), its templates copied under a new name too.
# A series folder without a `series.yml` is not a copied series and is left
# out.  A data frame, one row a template, by series and template --
# `series`, `template`, `label` (`NA` when none), `kind` (the one kind its
# blocks and cards apply to, inst/spec/kinds.yml, else a "table") and `file`
# (the study's copy); no rows when the study has copied none.  A style
# definition (page_standard, page_small ...: R/tpl_chain.R
# .tpl_style_flags()) is the look a template extends, no template: left out.
.series_templates <- function(study_dir) {
  fn <- ".series_templates()"
  study_dir <- .study_check_dir(study_dir, fn)
  root <- .study_series_root(study_dir)
  series <- if (dir.exists(root)) sort(list.dirs(root, full.names = FALSE, recursive = FALSE)) else character()
  series <- series[grepl(.series_name_re, series) & file.exists(.series_spec_file(file.path(root, series)))]
  .series_template_rows(root, series, study_dir)
}

# The rows of .series_templates() for the series folders `series` under the
# folder `root` (a study's copy, or the package's series folder: `study_dir`
# NULL then): one row a template, a style definition left out
.series_template_rows <- function(root, series, study_dir = NULL) {
  rows <- list()
  for (s in series) {
    tpl <- sort(sub("[.]yml$", "", list.files(.series_templates_dir(file.path(root, s)), "[.]yml$")))
    for (t in tpl) {
      f <- .series_template_file(file.path(root, s), t)
      h <- .study_tpl_head(f, paste0(s, "/", t), study_dir)
      if (h$style) next
      rows[[length(rows) + 1L]] <- data.frame(
        series = s, template = t, label = h$label,
        kind = h$kind, ai = h$ai, file = normalizePath(f, winslash = "/", mustWork = TRUE),
        stringsAsFactors = FALSE)
    }
  }
  if (length(rows)) return(do.call(rbind, rows))
  data.frame(series = character(), template = character(), label = character(),
             kind = character(), ai = logical(), file = character(), stringsAsFactors = FALSE)
}

# A template's label, kind and `ai` flag (`f` its file in the study's copy, `template`
# "<series>/<name>"): its definition's chain (R/tpl_chain.R) read, its kind
# the one kind of its blocks and cards (the kinds table), else a table.  A
# chain that cannot be read: the file alone, as one definition.
.study_tpl_head <- function(f, template, study_dir) {
  y <- tryCatch(.tpl_def(template, study_dir), error = function(e) NULL)
  if (is.null(y)) {
    y <- tryCatch(.series_read_yaml(f), error = function(e) NULL)
    if (!is.list(y)) y <- list()
    k <- .tpl_kind_items(y, "")
    attr(y, "kinds") <- if (nrow(k)) Reduce(intersect, strsplit(k$kinds, "|", fixed = TRUE)) else character()
  }
  one <- function(v) if (is.character(v) && length(v) == 1L && !is.na(v) && nzchar(v)) v else NA_character_
  # (`ai: false`, the template's own key, not its parents': no AI candidate,
  # tflspec 1-5-8, SR1198; true when not written)
  own <- tryCatch(.series_read_yaml(f), error = function(e) NULL)
  list(label = one(y[["label"]]), kind = .tpl_kind_of(y), ai = !isFALSE(if (is.list(own)) own[["ai"]]),
       style = identical(attr(y, "style"), sub("^.*/", "", template)))
}
