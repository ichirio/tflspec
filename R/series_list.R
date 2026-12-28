# The series sources (the company's and tflspec's own folders, and the
# installed packages that hold a series): what a screen lists.  A study's own
# copies are in R/study_templates.R.

#' The series found
#'
#' `tfl_series_list()` lists the series in the source folders
#' [tfl_series_dir()] looks in, then those in the installed packages: a
#' package holds a series when it has `series/<series>/series.yml`
#' (`inst/series/` in its source), whatever its name is and whether or not it
#' is loaded.  A series's name is listed once: the first found wins (the
#' folders, then the packages in the order of [.libPaths()]); a package's
#' series left out so is said once a session.  A study does not read these
#' folders: it reads its own copy of a series
#' (`tflplanner::tfl_copy_templates()`; for a package's, give it `dir`, the
#' folder above the series' `path`).  Nothing but this list looks into the
#' installed packages.
#'
#' @param dir A folder (or folders) of series, looked in first.
#' @return A data frame -- `name`, `label`, `released`, `path`, `source`
#'   (`"dir"`, `"option"`, `"company"` -- a company package's, the option
#'   `tflspec.series_packages` -- `"package"`, tflspec's own, or
#'   `"installed"`, another installed package's) and `package` (that installed
#'   package's name, else `NA`).
#' @seealso [tfl_series_dir()], `tflplanner::tfl_copy_templates()`
#' @examples
#' tfl_series_list()[, c("name", "label", "source", "package")]
#' @keywords internal
#' @export
tfl_series_list <- function(dir = NULL) {
  s <- .series_search(dir)
  rows <- list()
  # (name -> the folder listed for it)
  seen <- character()
  add <- function(name, path, source, package = NA_character_) {
    # (a series.yml that does not read is listed with no label: what reads
    # the series says why)
    y <- tryCatch(.series_read_yaml(.series_spec_file(path)), error = function(e) list())
    if (!is.list(y)) y <- list()
    path <- normalizePath(path, winslash = "/", mustWork = TRUE)
    seen[[name]] <<- path
    rows[[length(rows) + 1L]] <<- data.frame(
      name = name, label = as.character(y$label %||% NA_character_),
      released = as.character(y$released %||% NA_character_),
      path = path, source = source, package = package, stringsAsFactors = FALSE)
  }
  for (i in seq_along(s$dirs)) {
    d <- s$dirs[[i]]
    if (!nzchar(d) || !dir.exists(d)) next
    for (nm in .series_in(d)) if (!nm %in% names(seen)) add(nm, file.path(d, nm), s$source[[i]])
  }
  has <- .series_installed()
  for (i in seq_len(nrow(has))) {
    nm <- has$name[i]
    if (nm %in% names(seen)) {
      .series_hidden_say(nm, has$path[i], has$package[i], seen[[nm]])
    } else {
      add(nm, has$path[i], "installed", has$package[i])
    }
  }
  if (!length(rows)) {
    return(data.frame(name = character(), label = character(), released = character(), path = character(),
                      source = character(), package = character(), stringsAsFactors = FALSE))
  }
  do.call(rbind, rows)
}

# the series of a folder of series
.series_in <- function(d) {
  nm <- sort(list.files(d))
  nm[grepl(.series_name_re, nm) & file.exists(.series_spec_file(file.path(d, nm)))]
}

# The series in the installed packages, tflspec's own left out: name, path and
# package; a package from the library library() would take it from
.series_installed <- function(lib = .libPaths()) {
  out <- list(data.frame(name = character(), path = character(), package = character(),
                         stringsAsFactors = FALSE))
  for (l in lib) {
    pk <- setdiff(list.files(l), "tflspec")
    for (p in pk[dir.exists(file.path(l, pk, "series"))]) {
      at <- find.package(p, lib.loc = lib, quiet = TRUE)
      if (!length(at) || normalizePath(at[1L], "/") != normalizePath(file.path(l, p), "/")) next
      d <- file.path(l, p, "series")
      nm <- .series_in(d)
      out[[length(out) + 1L]] <- data.frame(name = nm, path = file.path(d, nm), package = rep(p, length(nm)),
                                            stringsAsFactors = FALSE)
    }
  }
  do.call(rbind, out)
}

# a package's series whose name is listed already, said once a session
.series_hidden <- new.env(parent = emptyenv())
.series_hidden_say <- function(series, path, package, listed) {
  path <- normalizePath(path, winslash = "/", mustWork = TRUE)
  key <- paste(path, listed, sep = "\n")
  if (identical(path, listed) || !is.null(.series_hidden[[key]])) return(invisible())
  assign(key, TRUE, envir = .series_hidden)
  message("The series ", series, " of the installed package ", package, " is not listed: the series of that ",
          "name in ", listed, " comes first.")
}
