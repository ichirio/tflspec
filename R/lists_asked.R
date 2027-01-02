# Which of the study's code lists a report asked for (tflplanner#933).
#
# A report is made of a few of the study's code lists; a caller that keeps what
# it made (tflplanner: programs, rows) holds it to those alone.
# While .lists_asked() runs `f()`, the study's lists note each name asked for,
# found or not.  A reader that takes them whole (names(), lapply(), length()) is
# noted as asking for all of them, "*": a reader not thought of here makes an
# answer be made again too often, never too seldom.  What a kept answer asked for
# is kept with it and asked again when it is taken (.once(), .keep_pure()).

.lists_note <- new.env(parent = emptyenv())
.lists_note$names <- NULL   # NULL: nobody notes

.lists_ask <- function(names) {
  if (!is.null(.lists_note$names)) .lists_note$names <- unique(c(.lists_note$names, names))
  invisible()
}

# `f()`'s value and the names asked for while it ran: list(value = , asked = ).
# One inside another: the outer one has the names of both (`outer = FALSE`: a
# maker of several reports' parts, which says itself whose lists were asked for)
.lists_asked <- function(f, outer = TRUE) {
  before <- .lists_note$names
  .lists_note$names <- character()
  on.exit(.lists_note$names <- if (!is.null(before)) unique(c(before, if (outer) .lists_note$names)))
  value <- f()
  list(value = value, asked = sort(.lists_note$names))
}

# The study's lists as every reader has them: each asked for is noted.  The one
# place they are made (.study_codelists_with_series()) puts the class on, so no
# way in can be forgotten.  (unlist(), for () and attr() ask no method: a reader
# that uses them says itself what it asked for, .lists_ask())
.lists_noting <- function(cl) {
  if (is.list(cl)) class(cl) <- "tfl_lists"
  cl
}
.lists_plain <- function(x) {
  if (inherits(x, "tfl_lists")) class(x) <- NULL
  x
}

#' @export
`$.tfl_lists` <- function(x, name) {
  # (by its exact name, as the programs read them: codelists_exact())
  .lists_ask(name)
  .lists_plain(x)[[name]]
}
#' @export
`[[.tfl_lists` <- function(x, i, ...) {
  .lists_ask(if (is.character(i)) i[1L] else "*")
  .lists_plain(x)[[i, ...]]
}
#' @export
`[.tfl_lists` <- function(x, i) {
  if (missing(i)) return(as.list(x))
  .lists_ask(if (is.character(i)) i else "*")
  .lists_plain(x)[i]
}
#' @export
names.tfl_lists <- function(x) {
  .lists_ask("*")
  names(.lists_plain(x))
}
#' @export
length.tfl_lists <- function(x) {
  .lists_ask("*")
  length(.lists_plain(x))
}
#' @export
as.list.tfl_lists <- function(x, ...) {
  .lists_ask("*")
  .lists_plain(x)
}
