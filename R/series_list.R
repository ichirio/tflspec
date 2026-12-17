# The series sources (the company's and tflspec's own folders, and the
# installed packages that hold a series): what a screen lists.  A study's own
# copies are in R/study_templates.R.

#' The series found
#'
#' `tfl_series_list()` lists the series in the source folders
#' [tfl_series_dir()] looks in (the first folder that has a series's name
#' wins), then those in the installed packages: a package holds a series when
#' it has `series/<series>/series.yml` (`inst/series/` in its source),
#' whatever its name is and whether or not it is loaded.  Two packages with a
#' series of one name are two rows.  A series in a package that cannot be read
#' is left out, with a message.
#'
#' A study does not read these folders: it reads its own copy of a series
#' (`tflplanner::tfl_copy_templates()`, with `dir`, the folder above the
#' series' `path`, for a package's), or the folder given with it
#' (`tfl_read_study_spec(series_dir = )`).  Nothing but this list looks into
#' the installed packages.
#'
#' @param dir A folder (or folders) of series, looked in first.
#' @return A data frame -- `name`, `label`, `released`, `path`, `source`
#'   (`"dir"`, `"option"`, `"package"` -- tflspec's own -- or `"installed"`,
#'   another installed package's) and `package` (that package's name, else
#'   `NA`).
#' @seealso [tfl_series_dir()], `tflplanner::tfl_copy_templates()`
#' @examples
#' tfl_series_list()[, c("name", "label", "source", "package")]
#' @export
tfl_series_list <- function(dir = NULL) {
  s <- .series_search(dir)
  rows <- list()
  row <- function(name, path, source, y, package = NA_character_) {
    data.frame(name = name, label = as.character(y$label %||% NA_character_),
               released = as.character(y$released %||% NA_character_),
               path = normalizePath(path, winslash = "/", mustWork = TRUE),
               source = source, package = package, stringsAsFactors = FALSE)
  }
  seen <- character()
  for (i in seq_along(s$dirs)) {
    d <- s$dirs[[i]]
    if (!nzchar(d) || !dir.exists(d)) next
    for (nm in sort(list.files(d))) {
      f <- .series_spec_file(file.path(d, nm))
      if (nm %in% seen || !file.exists(f) || !grepl(.series_name_re, nm)) next
      seen <- c(seen, nm)
      y <- tryCatch(.series_read_yaml(f), error = function(e) list())
      rows[[length(rows) + 1L]] <- row(nm, file.path(d, nm), s$source[[i]], y)
    }
  }
  has <- .series_installed()
  for (i in seq_len(nrow(has))) {
    y <- .series_installed_read(has$path[i], has$name[i], has$package[i])
    if (!is.null(y)) {
      rows[[length(rows) + 1L]] <- row(has$name[i], has$path[i], "installed", y, has$package[i])
    }
  }
  if (!length(rows)) {
    return(data.frame(name = character(), label = character(), released = character(), path = character(),
                      source = character(), package = character(), stringsAsFactors = FALSE))
  }
  do.call(rbind, rows)
}

# The series in the installed packages, tflspec's own left out: name, path and
# package, a package from the first library that has it (as library() takes it)
.series_installed <- function(lib = .libPaths()) {
  seen <- character()
  out <- list()
  for (l in lib) {
    pk <- setdiff(list.files(l, pattern = "^[A-Za-z][A-Za-z0-9.]*$"), c(seen, "tflspec"))
    pk <- pk[file.exists(file.path(l, pk, "DESCRIPTION"))]
    seen <- c(seen, pk)
    for (p in pk[dir.exists(file.path(l, pk, "series"))]) {
      d <- file.path(l, p, "series")
      s <- list.files(d, pattern = .series_name_re)
      s <- s[file.exists(.series_spec_file(file.path(d, s)))]
      out[[length(out) + 1L]] <- data.frame(name = s, path = file.path(d, s), package = rep(p, length(s)),
                                            stringsAsFactors = FALSE)
    }
  }
  if (!length(out)) return(data.frame(name = character(), path = character(), package = character()))
  do.call(rbind, out)
}

# ... one's series.yml, NULL when it does not read (said once a session)
.series_installed_said <- new.env(parent = emptyenv())
.series_installed_read <- function(path, series, package) {
  tryCatch({
    s <- .series_read_at(path, series, "tfl_series_list()")
    list(label = s$label, released = s$released)
  }, error = function(e) {
    if (is.null(.series_installed_said[[path]])) {
      assign(path, TRUE, envir = .series_installed_said)
      message("The series ", series, " of the installed package ", package, " cannot be read and is not listed: ",
              conditionMessage(e))
    }
    NULL
  })
}
