#' Code object of a figure script
#' @param x A `tfl_code` object.
#' @param ... Unused.
#' @return `x`, invisibly (the script is printed).
#' @export
print.tfl_code <- function(x, ...) {
  cat(x, sep = "\n\n")
  invisible(x)
}

pp_prep_adam <- function(adam) if (is.null(adam)) NULL else tfl_read_adam(adam)
