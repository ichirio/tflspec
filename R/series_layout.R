# The folders and files of a series, one definition:
# inst/spec/series_layout.yml.  Code that finds a series' SPEC, its
# templates or its functions takes the names from here, not names of its
# own.  Internal; tflplanner reads them (R/tflplanner_exports.R).

# The series layout: a named character vector, `spec` (series.yml),
# `templates` (templates) and `functions` (R), relative to the series folder
.series_layout <- function() {
  if (!is.null(.series_layout_cache$v)) return(.series_layout_cache$v)
  f <- system.file("spec", "series_layout.yml", package = "tflspec")
  if (!nzchar(f)) stop("tflspec: inst/spec/series_layout.yml is missing.", call. = FALSE)
  y <- yaml::read_yaml(f)
  v <- vapply(y, as.character, "")
  .series_layout_cache$v <- v
  v
}

.series_layout_cache <- new.env(parent = emptyenv())

# The series SPEC's file name (series.yml); with `dir`, its path in that
# series folder
.series_spec_file <- function(dir = NULL) {
  f <- .series_layout()[["spec"]]
  if (is.null(dir)) f else file.path(dir, f)
}

# The templates folder's name (templates); with `dir`, its path in that
# series folder
.series_templates_dir <- function(dir = NULL) {
  f <- .series_layout()[["templates"]]
  if (is.null(dir)) f else file.path(dir, f)
}

# A template's file in a series folder: templates/<name>.yml
.series_template_file <- function(dir, name) {
  file.path(.series_templates_dir(dir), paste0(name, ".yml"))
}

# The series' functions folder (R); with `dir`, its path in that series
# folder
.series_functions_dir <- function(dir = NULL) {
  f <- .series_layout()[["functions"]]
  if (is.null(dir)) f else file.path(dir, f)
}
