# The series base: tflspec_v1 written out as a new series in the form of an
# R package's source (canon 12-04), for a company to start its own series
# from (PS-12; scopes/templates TPL-3).

#' Start a series from tflspec_v1 (the series base)
#'
#' `tfl_series_base()` writes tflspec's own series, `tflspec_v1`, as a new
#' series in the form of an R package's source, the start of a company's
#' series:
#'
#' - `DESCRIPTION` and `NAMESPACE` (the package `package`, exporting the
#'   series' functions),
#' - `R/`: the series' functions, one a file (the samples of tflspec_v1;
#'   delete those not wanted),
#' - `inst/series.yml`: the common file, with the new `name:`, `package:`,
#'   `label:` and `released:`, and the values of tflspec_v1,
#' - `inst/templates/`: every template of tflspec_v1,
#' - `README.md`: tflspec_v1's, saying what the folder holds, and `LICENSE`
#'   (a line to replace with the company's licence).
#'
#' The folder is used as it is (put it, named `name`, in a folder of
#' series: [tfl_series_dir()] reads `inst/series.yml` and `R/`), or
#' installed as a package.  Templates tflspec adds later are copied into it
#' one by one, the missing ones only.
#'
#' @param path The folder to write; it must not exist, or be empty.  By
#'   convention its last part is `name`.
#' @param name The new series's name: lower-case letters, digits and `_`,
#'   starting with a letter (e.g. `acme_v1`).  Not `tflspec_v1`.
#' @param package The R package's name of the new series.  The default is
#'   the recommended one, `tflspec.ext.<name>` with `_` as `.`.
#' @param label The series's label (one line), `NULL` for
#'   `"<name> templates"`.
#' @return `path`, invisibly.
#' @seealso [tfl_series_dir()], [tfl_series_read()]
#' @examples
#' d <- file.path(tempfile("series"), "acme_v1")
#' tfl_series_base(d, "acme_v1")
#' list.files(d, recursive = TRUE)[1:6]
#' tfl_series_read("acme_v1", dir = dirname(d))$package
#' unlink(dirname(d), recursive = TRUE)
#' @export
tfl_series_base <- function(path, name, package = .series_base_package(name), label = NULL) {
  fn <- "tfl_series_base()"
  .series_check_name(name, fn)
  # (a series the package ships, inst/series/<name>: the new one needs its own)
  if (name %in% basename(list.dirs(system.file("series", package = "tflspec"), recursive = FALSE))) {
    stop(fn, ": the new series needs a name of its own, not ", name, " (a series tflspec ships).",
         call. = FALSE)
  }
  if (!is.character(package) || length(package) != 1L || is.na(package) ||
      !grepl("^[A-Za-z][A-Za-z0-9.]*[A-Za-z0-9]$", package)) {
    stop(fn, ": package is an R package's name (letters, digits and ., starting with a ",
         "letter); got ", .what(package), ".", call. = FALSE)
  }
  if (is.null(label)) label <- paste(name, "templates")
  if (!is.character(label) || length(label) != 1L || is.na(label) || grepl("\n", label)) {
    stop(fn, ": label is one line of text.", call. = FALSE)
  }
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path)) {
    stop(fn, ": path is a folder's path.", call. = FALSE)
  }
  if (dir.exists(path) && length(list.files(path, all.files = TRUE, no.. = TRUE))) {
    stop(fn, ": ", path, " is not empty; give a new folder.", call. = FALSE)
  }
  if (file.exists(path) && !dir.exists(path)) {
    stop(fn, ": ", path, " is a file; give a new folder.", call. = FALSE)
  }
  from <- system.file("series", "tflspec_v1", package = "tflspec")
  if (!nzchar(from)) stop(fn, ": tflspec's series tflspec_v1 is not installed.", call. = FALSE)

  dir.create(.series_templates_dir(file.path(path, "inst")), recursive = TRUE, showWarnings = FALSE)
  dir.create(.series_functions_dir(path), showWarnings = FALSE)
  tpl <- list.files(.series_templates_dir(from), pattern = "[.]yml$", full.names = TRUE)
  ok <- file.copy(tpl, .series_templates_dir(file.path(path, "inst")))
  rs <- list.files(.series_functions_dir(from), pattern = "[.][Rr]$", full.names = TRUE)
  ok <- c(ok, file.copy(rs, .series_functions_dir(path)))
  if (file.exists(file.path(from, "README.md"))) {
    ok <- c(ok, file.copy(file.path(from, "README.md"), path))
  }
  if (!all(ok)) stop(fn, ": could not copy tflspec_v1 into ", path, ".", call. = FALSE)

  yml <- .series_base_yml(readLines(.series_spec_file(from), encoding = "UTF-8", warn = FALSE),
                          name = name, package = package, label = label,
                          fn = fn)
  writeLines(enc2utf8(yml), .series_spec_file(file.path(path, "inst")), useBytes = TRUE)

  fns <- sub("[.][Rr]$", "", basename(rs))
  ver <- as.character(utils::packageVersion("tflspec"))
  desc <- c(Package = package, Title = paste("The", name, "Series of tflspec Templates"),
            Version = "0.0.1",
            Description = paste0("The series ", name, " of tflspec templates: the template SPECs ",
                                 "(inst/templates/), the common values (inst/series.yml) and ",
                                 "the series' functions (R/). Started from tflspec_v1 (tflspec ",
                                 ver, ")."),
            License = "file LICENSE", Encoding = "UTF-8",
            Imports = "tflspec")
  write.dcf(t(desc), file.path(path, "DESCRIPTION"))
  writeLines("The licence of this series: write your own here.", file.path(path, "LICENSE"))
  writeLines(c("# the series' functions, one a file in R/", sprintf("export(%s)", fns)),
             file.path(path, "NAMESPACE"))
  invisible(path)
}

# the recommended package name of a series (canon 12-04): tflspec.ext.<name>,
# `_` as `.`
.series_base_package <- function(name) paste0("tflspec.ext.", gsub("_", ".", name, fixed = TRUE))

# tflspec_v1's series.yml lines with the new series's name:, package:,
# label: and released: (one top-level line each); its comments and values kept
.series_base_yml <- function(lines, name, package, label, fn) {
  set <- c(name = name, package = package, label = .yaml_quote(label),
           released = format(Sys.Date()))
  for (k in names(set)) {
    i <- grep(paste0("^", k, ":"), lines)
    if (length(i) != 1L) stop(fn, ": tflspec_v1's series.yml has no one `", k, ":` line.", call. = FALSE)
    lines[[i]] <- paste0(k, ": ", set[[k]])
  }
  c(sprintf("# %s: started from tflspec_v1 (tflspec %s) on %s by tfl_series_base().",
            name, utils::packageVersion("tflspec"), format(Sys.Date())),
    lines)
}

# a one-line text as a YAML double-quoted scalar
.yaml_quote <- function(x) paste0("\"", gsub("\"", "\\\\\"", gsub("\\", "\\\\", x, fixed = TRUE)), "\"")
