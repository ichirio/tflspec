#' Read ADaM datasets
#'
#' @param x A folder containing `.xpt`, `.sas7bdat`, `.rds` or `.rda`
#'   (`.RData`, one dataset a file) files, or a named list of data frames.
#'   `.xpt` and `.sas7bdat` files need the haven package.  Anything else, or a
#'   folder with none of these files, is an error.
#' @return A named list of data frames; names are upper-case dataset names.
#' @examples
#' adam <- tfl_read_adam(list(adsl = data.frame(USUBJID = c("S-1", "S-2"),
#'                                            AGE = c(34, 51))))
#' names(adam)
#' @export
tfl_read_adam <- function(x) {
  if (is.list(x) && !is.data.frame(x)) {
    if (is.null(names(x)) || any(names(x) == "")) stop("`x` must be a named list.", call. = FALSE)
    out <- lapply(x, as.data.frame)
    names(out) <- toupper(names(x))
    return(out)
  }
  if (!is.character(x) || length(x) != 1 || !dir.exists(x)) {
    stop("`x` must be a folder or a named list of data frames.", call. = FALSE)
  }
  files <- list.files(x, pattern = .data_pattern(.data_folder_exts), full.names = TRUE,
                      ignore.case = TRUE)
  if (!length(files)) stop("No .xpt / .sas7bdat / .rds / .rda files in ", x, call. = FALSE)
  out <- lapply(files, .data_read)
  names(out) <- toupper(tools::file_path_sans_ext(basename(files)))
  lapply(out, as.data.frame)
}
