# A study's SPEC files and folders, one definition:
# inst/spec/study_files.yml.  Code that reads or writes study.yml,
# data.yml, defaults.yml, options.yml, toc.yml, _assumptions.yml, the
# outputs folder or the series folder takes the names from here.
# Internal; tflplanner reads them (R/tflplanner_exports.R).

# The study's files: a named character vector of names (`study`, `data`,
# `defaults`, `options`, `toc`, `assumptions`, `outputs`, `series`), with
# attribute `where`: "study" (in the study folder) or "spec" (in its SPEC
# folder)
.study_files <- function() {
  if (!is.null(.study_files_cache$v)) return(.study_files_cache$v)
  f <- system.file("spec", "study_files.yml", package = "tflspec")
  if (!nzchar(f)) stop("tflspec: inst/spec/study_files.yml is missing.", call. = FALSE)
  y <- yaml::read_yaml(f)
  v <- unlist(lapply(c("study", "spec"), function(w) vapply(y[[w]], as.character, "")))
  attr(v, "where") <- rep(c("study", "spec"), c(length(y$study), length(y$spec)))
  .study_files_cache$v <- v
  v
}

.study_files_cache <- new.env(parent = emptyenv())

# One study file's name (`key` as in study_files.yml: "data" gives
# data.yml)
.study_file <- function(key) {
  v <- .study_files()
  i <- match(key, names(v))
  if (anyNA(i)) stop("tflspec: no study file '", key[is.na(i)][1L], "'.", call. = FALSE)
  unname(v[i])
}

# One study file's path: relative to the study folder (study.yml,
# spec/data.yml: the others are in its SPEC folder, the layout's `spec`);
# with `dir` (a study folder), in that folder
.study_path <- function(key, dir = NULL) {
  f <- .study_file(key)
  where <- attr(.study_files(), "where")[match(key, names(.study_files()))]
  rel <- ifelse(where == "study", f, file.path(tfl_study_layout()[["spec"]], f))
  if (is.null(dir)) rel else file.path(dir, rel)
}
