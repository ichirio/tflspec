# Where the series of a study's reports are read from (tflspec 1-2-1-4,
# SR1300, SR1302-SR1304).  For each series, in order:
#
#   1. the study's copy, <study>/spec/series/<series>/ (R/study_templates.R);
#   2. the folder given with the study, tfl_read_study_spec(series_dir = );
#   3. the option tflspec.series_dir.
#
# The order is a series', not a template's: a study that has a folder of a
# series reads nothing of it elsewhere.  tflspec's bundled series are read
# only when they are given so.  Every reader of a study's series asks here.
#
# The folders of 2 and 3 as the study was read go with the study's folder, as
# the attribute "series_dir" of its path (`study$dir`, a `study_dir`
# argument): the code makers unset the option (R/code_options.R), and the
# study still has its series.  .study_dir_norm() keeps it where a path is
# made full.

# `dir` (a study's folder) with the folders its series are also looked for
# in: `series_dir` (NULL: as `dir` has them), then the option's
.study_dir_with <- function(dir, series_dir = NULL, fn = "tfl_read_study_spec()") {
  given <- if (length(series_dir)) .study_series_dir_check(series_dir, fn) else attr(dir, "series_dir")
  opt <- .study_series_option()
  all <- unique(c(given, normalizePath(opt[dir.exists(opt)], "/", mustWork = TRUE)))
  structure(as.character(dir), series_dir = if (length(all)) all)
}
.study_series_dir_check <- function(series_dir, fn) {
  if (!is.character(series_dir) || anyNA(series_dir) || !all(nzchar(series_dir))) {
    stop(fn, ": `series_dir` is the folder that holds the series' folders (`<series_dir>/acme_v1/series.yml`).",
         call. = FALSE)
  }
  gone <- series_dir[!dir.exists(series_dir)]
  if (length(gone)) stop(fn, ": `series_dir`: no folder ", paste(gone, collapse = ", "), ".", call. = FALSE)
  one <- series_dir[file.exists(.series_spec_file(series_dir))]
  if (length(one)) {
    stop(fn, ": `series_dir` is the folder above a series' folder: give ", dirname(one[1L]), ", not ",
         one[1L], ".", call. = FALSE)
  }
  normalizePath(series_dir, "/", mustWork = TRUE)
}
# The option's folders.  The option tflspec.series_copy_only (TRUE: tflplanner
# sets it) leaves them out: they are then only what a series is copied from.
.study_series_option <- function() {
  if (isTRUE(getOption("tflspec.series_copy_only"))) return(character())
  d <- as.character(unlist(.ctx("series_dir")))
  d[nzchar(d)]
}

# The full path of a study's folder, the folders given with it kept
.study_dir_norm <- function(dir, mustWork = FALSE) {
  structure(normalizePath(dir, winslash = "/", mustWork = mustWork), series_dir = attr(dir, "series_dir"))
}

# The folders outside the study its series are looked for in: the ones it was
# read with, then the option's (a study given by its path)
.study_series_dirs <- function(study_dir) unique(c(attr(study_dir, "series_dir"), .study_series_option()))

# The folder of `series` for a study: list(path, copy), `copy` TRUE when it
# is the study's own.  In no place: the copy's path, which is not there.
.study_series_at <- function(study_dir, series) {
  own <- file.path(.study_series_root(study_dir), series)
  if (dir.exists(own)) return(list(path = own, copy = TRUE))
  for (d in .study_series_dirs(study_dir)) {
    f <- file.path(d, series)
    if (file.exists(.series_spec_file(f))) {
      f <- normalizePath(f, "/", mustWork = TRUE)
      .study_series_say(study_dir, series, f)
      return(list(path = f, copy = FALSE))
    }
  }
  list(path = own, copy = TRUE)
}

# ... its path alone
.study_series_path <- function(study_dir, series) .study_series_at(study_dir, series)$path

# A series read from outside its study is said once a session (SR1304)
.study_series_said <- new.env(parent = emptyenv())
.study_series_text <- function(series, path) {
  sprintf(paste0("series %s is read from %s, not from a copy in the study: a change there changes the ",
                 "study's reports"), series, path)
}
.study_series_say <- function(study_dir, series, path) {
  key <- paste(normalizePath(study_dir, "/", mustWork = FALSE), series, path, sep = "\n")
  if (!is.null(.study_series_said[[key]])) return(invisible())
  assign(key, TRUE, envir = .study_series_said)
  message(.study_series_text(series, path), ".")
}

# The folders of the series a study uses, by name: its copies, then the
# series its report files name that are outside it, each in name order
.study_series_folders <- function(study_dir) {
  root <- .study_series_root(study_dir)
  own <- .study_series_copies(dirname(root))
  out <- stats::setNames(file.path(root, own), own)
  if (!length(.study_series_dirs(study_dir))) return(out)
  for (s in setdiff(.study_series_named(study_dir), own)) {
    at <- .study_series_at(study_dir, s)
    if (!at$copy) out[[s]] <- at$path
  }
  out
}

# The series outside a study that its reports use: name -> folder
.study_series_outside <- function(study_dir) {
  f <- .study_series_folders(study_dir)
  f[!startsWith(f, paste0(.study_series_root(study_dir), "/"))]
}

# The series the report files of a study name (`<series>/<template>` on a
# `template:` or `name:` line, or an item of a list of them), in name order.
# Read as text, so that a file that does not read is its reader's to say; a
# name that is no series is in no folder.  Kept while the files stay as they
# are (asked for each report of a study).
.study_series_memo <- new.env(parent = emptyenv())
.study_series_named <- function(study_dir) {
  d <- .outputs_dir(study_dir)
  files <- if (dir.exists(d)) list.files(d, "[.]ya?ml$", recursive = TRUE, full.names = TRUE)
  md5 <- unname(tools::md5sum(files))
  if (identical(.study_series_memo$files, files) && identical(.study_series_memo$md5, md5)) {
    return(.study_series_memo$named)
  }
  hit <- unlist(lapply(files, function(f) {
    l <- sub("[[:space:]]#.*$", "", readLines(f, warn = FALSE, encoding = "UTF-8"))
    l <- l[grepl("(^|[[:space:]{,])(template|name):|^[[:space:]]*- *[\"']?[a-z0-9_]+/[A-Za-z0-9_]+[\"']?[[:space:]]*$", l)]
    regmatches(l, gregexpr("(?<![A-Za-z0-9_/.])[a-z][a-z0-9_]*(?=/[A-Za-z])", l, perl = TRUE))
  }))
  .study_series_memo$files <- files
  .study_series_memo$md5 <- md5
  .study_series_memo$named <- sort(unique(as.character(hit)))
  .study_series_memo$named
}

# How a study gets a series with tflspec alone (SR1303): the line to write.
# A bundled series' folder is tflspec's own.
.study_series_hint <- function(study_dir, series) {
  bundled <- file.exists(.series_spec_file(file.path(system.file("series", package = "tflspec"), series)))
  sprintf("to read series %s from a folder outside the study, tfl_read_study_spec(%s, series_dir = %s)",
          series, q(as.character(study_dir)),
          if (bundled) "system.file(\"series\", package = \"tflspec\")" else
            sprintf("\"<the folder that holds %s>\"", series))
}
