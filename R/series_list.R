# The series sources (the company's and tflspec's own folders): what a
# screen lists.  A study's own copies are in R/study_templates.R.

#' The series found
#'
#' `tfl_series_list()` lists the series in the source folders
#' [tfl_series_dir()] looks in (the first folder that has a series's name
#' wins).  A study does not read these folders: it reads its own copy of a
#' series (`tflplanner::tfl_copy_templates()`).
#'
#' @param dir A folder (or folders) of series, looked in first.
#' @return A data frame -- `name`, `label`, `released`, `path`, `source`
#'   (`"dir"`, `"option"`, `"company"` -- a company package's, the option
#'   `tflspec.series_packages` -- or `"package"`, tflspec's own).
#' @seealso [tfl_series_dir()], `tflplanner::tfl_copy_templates()`
#' @examples
#' tfl_series_list()[, c("name", "label", "source")]
#' @keywords internal
#' @export
tfl_series_list <- function(dir = NULL) {
  s <- .series_search(dir)
  src <- s$source
  dirs <- s$dirs
  rows <- list()
  seen <- character()
  for (i in seq_along(dirs)) {
    d <- dirs[[i]]
    if (!nzchar(d) || !dir.exists(d)) next
    for (s in sort(list.files(d))) {
      f <- .series_spec_file(file.path(d, s))
      if (s %in% seen || !file.exists(f) || !grepl(.series_name_re, s)) next
      seen <- c(seen, s)
      y <- tryCatch(.series_read_yaml(f), error = function(e) list())
      rows[[length(rows) + 1L]] <- data.frame(
        name = s, label = as.character(y$label %||% NA_character_),
        released = as.character(y$released %||% NA_character_),
        path = normalizePath(file.path(d, s), winslash = "/", mustWork = TRUE),
        source = src[[i]], stringsAsFactors = FALSE)
    }
  }
  if (!length(rows)) {
    return(data.frame(name = character(), label = character(), released = character(),
                      path = character(), source = character(), stringsAsFactors = FALSE))
  }
  do.call(rbind, rows)
}
