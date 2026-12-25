# ---- figure pagination: the part the figure templates with rows share -----------
#
# spec 3-29 (SR1084-SR1098).  A figure with a row a record (a forest plot, a
# rate plot, a scatter reference plot) that is longer than a page is drawn a
# page at a time: the ordered rows are split `max_rows` at a time, one figure
# is drawn for each piece, and the list of figures goes to rtfreporter's
# rtf_figures(), which starts each on a new page.  What must be the same on
# every page (the axis range and ticks, the columns' widths) is worked out
# from ALL the rows, before the split, by the template's `shared` function.
#
# The part takes a table of rows and the rows of a page, nothing of the ARD:
# the split never changes what the ARD has (a page is a matter of layout).
# A generated program runs without tflspec: its figure function calls these
# functions, which the setup writes from tflspec's own (.fn_defs_lines()).

#' Split the rows of a figure into pages
#'
#' The rows, in the order they are given (the figure's order, after any
#' sorting), are cut `max_rows` at a time from the first; the last page has
#' the rest.  It is the one rule of [fig_paginate()], and it takes only a
#' table of rows and the rows of a page, so any figure's rows (the
#' hazard ratio rows of [forest_hr()] too) are split the same way.
#'
#' @param rows A data frame, a row of the figure each.
#' @param max_rows The most rows a page holds: a whole number, 1 or more.
#'   More rows go on to the next pages.
#' @return A list of data frames, a page each, in order; one page when
#'   `rows` has no more than `max_rows` rows.
#' @seealso [fig_paginate()]
#' @noRd
#' @examples
#' rows <- data.frame(label = letters[1:7])
#' vapply(fig_page_split(rows, 3), nrow, 0L)
fig_page_split <- function(rows, max_rows) {
  if (!is.data.frame(rows)) stop("fig_page_split(): `rows` is a data frame.", call. = FALSE)
  max_rows <- .fig_page_max_rows(max_rows)
  n <- nrow(rows)
  if (n <= max_rows) return(list(rows))
  at <- split(seq_len(n), (seq_len(n) - 1L) %/% max_rows)
  unname(lapply(at, function(i) rows[i, , drop = FALSE]))
}

# `max_rows` as a whole number, 1 or more; else stops, naming the argument
# and the value given
.fig_page_max_rows <- function(max_rows) {
  ok <- is.numeric(max_rows) && length(max_rows) == 1L && !is.na(max_rows) &&
    is.finite(max_rows) && max_rows >= 1 && max_rows == round(max_rows)
  if (!ok) {
    given <- if (is.atomic(max_rows) && length(max_rows)) {
      paste(format(max_rows), collapse = ", ")
    } else {
      class(max_rows)[1L]
    }
    stop(sprintf("`max_rows` is a whole number, 1 or more (the most rows a page of the figure holds); %s given.",
                 given), call. = FALSE)
  }
  # (a number past the integers' range is one page, as the rows cannot be more)
  as.integer(min(max_rows, .Machine$integer.max))
}

#' The pages of a figure with rows
#'
#' The part the figure templates with rows share: it splits the rows into
#' pages ([fig_page_split()]), draws one figure for each page with the
#' template's `draw` function, and gives the list of figures.  The list goes
#' to `rtfreporter::rtf_figures()` (a figure content function may return
#' it as it is), which starts each figure on a new page and draws all of
#' them at one size and resolution.
#'
#' What has to be the same on every page is worked out once, from all the
#' rows before the split: `shared(rows)` gives it (the axis range and ticks,
#' the columns' widths) and each page's `draw()` gets it.  Every page has the
#' same number of row places, `max_rows`, so a row is as high on the last
#' page as on the others; the last page's unused places stay empty
#' ([fig_page_y()] gives a row its place).  With no more rows than
#' `max_rows` there is one figure, drawn as without pagination
#' (`slots = NULL`).
#'
#' The split changes no row and reads no ARD, so the ARD is the same for any
#' `max_rows`; a figure that does not fit a page is a matter of layout, and
#' no argument that drops rows is asked for.
#'
#' @param rows A data frame, a row of the figure each, in the order drawn.
#' @param max_rows The most rows a page holds: a whole number, 1 or more.
#'   The series' `figure_max_rows` is a figure template's default.
#' @param draw A function `draw(rows, shared, slots)` that gives the ggplot
#'   of one page: the page's rows, what `shared` made, and the number of
#'   row places of the page (`NULL`: one page, as many as rows).
#' @param shared A function of all the rows that gives a list (or `NULL`:
#'   nothing shared), called once, before the split.
#' @return A list of ggplots, a page each, in order.
#' @seealso [fig_page_split()], [fig_page_y()]
#' @noRd
#' @examples
#' rows <- data.frame(label = paste("Row", 1:5), x = c(1, 3, 2, 5, 4))
#' draw <- function(rows, shared, slots) {
#'   y <- fig_page_y(nrow(rows), slots)
#'   ggplot2::ggplot(cbind(rows, y = y), ggplot2::aes(x, y)) +
#'     ggplot2::geom_point() +
#'     ggplot2::scale_x_continuous(limits = shared$xlim) +
#'     ggplot2::scale_y_continuous(limits = attr(y, "limits"))
#' }
#' pages <- fig_paginate(rows, 2, draw, function(rows) list(xlim = range(rows$x)))
#' length(pages)
fig_paginate <- function(rows, max_rows, draw, shared = NULL) {
  if (!is.data.frame(rows)) stop("fig_paginate(): `rows` is a data frame.", call. = FALSE)
  if (!is.function(draw)) stop("fig_paginate(): `draw` is a function of a page's rows.", call. = FALSE)
  max_rows <- .fig_page_max_rows(max_rows)
  # (all the rows first: the axes and the columns are the figure's, not a page's)
  if (!is.null(shared) && !is.function(shared) && !is.list(shared)) {
    stop("fig_paginate(): `shared` is a function of all the rows, or a list.", call. = FALSE)
  }
  common <- if (is.function(shared)) shared(rows) else shared %||% list()
  pages <- fig_page_split(rows, max_rows)
  slots <- if (length(pages) > 1L) max_rows
  lapply(pages, function(p) draw(p, common, slots))
}

#' The places of a page's rows
#'
#' The y position of each of `n` rows of a page, from the top, the first row
#' highest, for a figure drawn by [fig_paginate()].  With `slots` the page
#' has that many places (the same for every page), so the last page's rows
#' keep the height of the other pages' and the places left over stay
#' empty; with `slots = NULL` the places are the rows.
#'
#' @param n The number of rows of the page.
#' @param slots The number of row places of the page; `NULL` for `n`.
#' @return A numeric vector of `n` positions (`slots` for the first row,
#'   down to 1), with the attribute `limits`: the y range of the page,
#'   `c(0.5, slots + 0.5)`.
#' @seealso [fig_paginate()]
#' @noRd
#' @examples
#' fig_page_y(3, 5)
fig_page_y <- function(n, slots = NULL) {
  slots <- max(n, slots %||% n)
  structure(seq.int(slots, length.out = n, by = -1), limits = c(0.5, slots + 0.5))
}

#' The figures of a report step: one rtfplot() a page
#'
#' What a generated report gives `rtf_figures()` for a figure whose content
#' is a plot function: the function's value, one plot or a list of plots
#' (the pages of [fig_paginate()]), as a list of `rtfplot()` objects, all
#' drawn with the same `render_*` arguments.
#'
#' @param content A plot, or a plain list of plots (a page each).
#' @param ... Arguments of `rtfplot()` (`render_width`, `render_dpi`, ...).
#' @return A list of `rtfplot()` objects, in order.
#' @noRd
fig_rtfplots <- function(content, ...) {
  pages <- if (is.list(content) && is.null(oldClass(content))) content else list(content)
  lapply(pages, function(p) rtfreporter::rtfplot(p, ...))
}

#' Save the figure of a report step: a file a page
#'
#' One plot is saved to `file`; a plain list of more than one plot (the
#' pages of [fig_paginate()]) is saved a file a page, `<stem>_<k>.<ext>`,
#' k = 1, 2, ... in order. The files written are listed in `.<file>.pages`,
#' so a rerun removes only its own earlier pages.
#'
#' @param file The file name of one plot.
#' @param content A plot, or a plain list of plots.
#' @param ... Arguments of `ggplot2::ggsave()`.
#' @return The file names, invisibly.
#' @noRd
fig_save_pages <- function(file, content, ...) {
  if (!(is.list(content) && is.null(oldClass(content)))) content <- list(content)
  files <- if (length(content) > 1L) {
    sprintf("%s_%d.%s", tools::file_path_sans_ext(file), seq_along(content),
            tools::file_ext(file))
  } else {
    file
  }
  # (files of an earlier run, with more or fewer pages, are not left behind:
  # only the files this figure wrote, kept in a hidden manifest beside it, so a
  # report F_14_1 next to F_14 keeps its own F_14_1.png)
  # (a first run after this change has no manifest: page files of an earlier
  # version of this function stay, and are removed by hand)
  man <- file.path(dirname(file), paste0(".", basename(file), ".pages"))
  before <- if (file.exists(man)) readLines(man, warn = FALSE) else character()
  unlink(c(file, file.path(dirname(file), setdiff(before, basename(files)))))
  for (i in seq_along(content)) ggplot2::ggsave(files[i], content[[i]], ...)
  writeLines(basename(files), man)
  invisible(files)
}

# Does a figure's content hold a plot function that gives pages (a card of
# one of `.fig_paged_fns`)?
.fig_paged_fns <- "rate_plot"
.fig_paged_content <- function(content) {
  if (!is.list(content)) return(FALSE)
  any(vapply(content, function(x) {
    if (!is.list(x) || is.null(names(x))) return(FALSE)
    any(names(x) %in% .fig_paged_fns)
  }, NA))
}
