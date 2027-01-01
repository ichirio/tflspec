#' A figure's size on its report's page
#'
#' How big a figure report's figure is drawn and placed: the report sheet's
#' `figure_width_in` / `figure_height_in`, each a number of inches (that
#' size), `fit` (the page's body; `fit 80%` is that share of it) or blank
#' (the figure's own size, as rtfreporter places an image: `native`).  The body is the page (the page
#' sheet's `width_in` / `height_in`, else its `paper_size` in its
#' `orientation`) less its margins; its height less, too, the report's
#' title and footnote lines (and a line between each and the figure), at
#' the page's font size.  A report program draws the figure at this size
#' (its text the size its theme says) and the report places it so; the
#' dpi only sets how many pixels it has.
#'
#' A report of the YAML spec says its size under `page: rtf_figures:`, or on its
#' `rtfplot` item, and its size is the one its program draws: a figure that
#' fills the page leaves room for its header and footer too, and for the long
#' titles and footnotes as they wrap.
#'
#' @param spec A report definition ([tfl_read_table_spec()], [tfl_table_spec()]);
#'   or a report of the YAML spec ([tfl_output()]), as read or resolved.
#' @param output_id The report, when `spec` defines several.
#' @param native The figure's own size in inches, `c(width, height)`: what
#'   a blank gives (a study's figure style says it by the figure's kind;
#'   rtfreporter draws a plot at 6.5 x 4.5).
#' @param study For a YAML report as read: the study ([tfl_read_study_spec()]).
#' @return A list: `width_in`, `height_in` (inches, two decimals) and
#'   `mode` (`c(width = , height = )`: `"native"`, `"fit"` or `"fixed"`).
#' @examples
#' sp <- tfl_table_spec(
#'   report = data.frame(output_id = "F-1", type = "figure",
#'                       figure_width_in = "fit"),
#'   page = data.frame(output_id = NA, paper_size = "letter",
#'                     orientation = "landscape"),
#'   titles = data.frame(output_id = "F-1", line = c("1", "2"),
#'                       center = c("Figure 14.2.1", "Kaplan-Meier")))
#' tfl_fig_page_size(sp, "F-1")
#' @export
tfl_fig_page_size <- function(spec, output_id = NULL, native = c(6.5, 4.5), study = NULL) {
  if (inherits(spec, "tfl_output")) {
    if (!isTRUE(attr(spec, "resolved")) && !is.null(study)) spec <- tfl_resolve_output(spec, study)
    img <- if (.fig_new_content(spec$content)) .fig_split_content(spec$content)$image
    return(.fig_report_size(img, spec$page %||% list(), .output_tokens(spec, study), native))
  }
  sp <- .ard_spec_scope(.as_spec(spec, "table", "tfl_fig_page_size"), output_id)
  r <- .ard_spec_report_row(sp)
  pg <- if (nrow(sp$page)) .ard_spec_typed(sp$page[1L, ], "page") else list()
  lines <- length(.ard_spec_band(sp, "titles")) + length(.ard_spec_band(sp, "footnotes"))
  .fig_page_size(r, pg, lines, native)
}

# A page default as rtfreporter has it: the site's `rtfreporter.page.<key>`
# option (rtfreporter seeds it when it loads), else the default in
# rtfreporter::rtf_page()'s signature -- the numbers are rtfreporter's, not
# copied here.
.rtf_page_default <- function(key) {
  getOption(paste0("rtfreporter.page.", key)) %||%
    formals(rtfreporter::rtf_page)[[key]]
}

# the paper sizes rtfreporter knows, portrait (inches).  A copy of
# rtfreporter's internal `.paper_sizes` (R/rtfreport.R): rtfreporter exports
# no way to read them, so this is the one copy here.  They are rounded to two
# decimals (a figure's size is), so keep them in step by hand.
.fig_papers <- list(letter = c(8.5, 11), legal = c(8.5, 14), a4 = c(8.27, 11.69),
                    a3 = c(11.69, 16.54), a5 = c(5.83, 8.27))

# A figure's size cell: a number of inches, "fit", or blank (NA)
.fig_size_cell <- function(v) {
  v <- trimws(as.character(v %||% NA)[1L])
  if (is.na(v) || !nzchar(v)) return(NA)
  if (identical(tolower(v), "fit")) return("fit")
  # "fit 80%": a share of the body
  s <- regmatches(v, regexec("^fit\\s+([0-9.]+)\\s*%$", tolower(v)))[[1L]]
  if (length(s) == 2L && !is.na(suppressWarnings(as.numeric(s[[2L]]))) && as.numeric(s[[2L]]) > 0) {
    return(structure("fit", share = as.numeric(s[[2L]]) / 100))
  }
  n <- suppressWarnings(as.numeric(v))
  if (is.na(n) || n <= 0) stop("not a size", call. = FALSE)
  n
}

# The size from a report row (`figure_width_in`, `figure_height_in`), a page
# row, the number of title and footnote lines and the figure's own size
.fig_page_size <- function(r, pg, lines = 0L, native = c(6.5, 4.5)) {
  num <- function(v, d) {
    v <- suppressWarnings(as.numeric(v %||% NA))
    if (length(v) != 1L || is.na(v)) d else v
  }
  b <- .fig_body_in(pg)
  # a line: the page's font size (half-points; rtfreporter's 9 pt) and a
  # little leading; a line between the titles and the figure, and the
  # figure and the footnotes
  line_in <- b$line_in
  body <- c(b$width, max(b$height - ((if (is.function(lines)) 0 else lines) + 2L) * line_in, 1))
  cell <- list(tryCatch(.fig_size_cell(r$figure_width_in), error = function(e) NA),
               tryCatch(.fig_size_cell(r$figure_height_in), error = function(e) NA))
  mode <- vapply(cell, function(v) if (identical(as.character(v), "fit")) "fit" else
    if (is.na(v)) "native" else "fixed", "")
  share <- vapply(cell, function(v) attr(v, "share") %||% 1, 1)
  # (`lines` may be a function of the figure's width: the footnotes wrap at it)
  if (is.function(lines)) {
    w <- switch(mode[1L], fit = b$width * share[1L], native = native[1L], as.numeric(cell[[1L]]))
    lines <- lines(w)
    body <- c(b$width, max(b$height - (lines + 2L) * line_in, 1))
  }
  size <- vapply(1:2, function(k) switch(mode[k], fit = body[k] * share[k], native = native[k],
                                         as.numeric(cell[[k]])), 1)
  list(width_in = round(size[1L], 2L), height_in = round(size[2L], 2L),
       mode = c(width = mode[1L], height = mode[2L]))
}

# The page's body (inches): the paper (the page sheet's `width_in` /
# `height_in`, else its `paper_size` in its `orientation`) less its margins,
# and the height of a line of its font
.fig_body_in <- function(pg) {
  num <- function(v, d) {
    v <- suppressWarnings(as.numeric(v %||% NA))
    if (length(v) != 1L || is.na(v)) d else v
  }
  paper <- .fig_papers[[tolower(pg$paper_size %||% .rtf_page_default("paper_size"))]] %||%
    .fig_papers[[tolower(.rtf_page_default("paper_size"))]] %||% .fig_papers$letter
  landscape <- !identical(tolower(pg$orientation %||% .rtf_page_default("orientation")), "portrait")
  if (landscape) paper <- rev(paper)
  pw <- num(pg$width_in, paper[1L])
  ph <- num(pg$height_in, paper[2L])
  m <- function(side) {
    k <- paste0("margin_", side, "_in")
    num(pg[[k]], as.numeric(.rtf_page_default(k)))
  }
  # (the fallback 18, rtfreporter's factory font size, is in the options table)
  fs <- "rtfreporter.font_size_half_points"
  hp <- num(pg$font_size_half_points, getOption(fs, .option_default(fs)))
  list(width = pw - m("left") - m("right"), height = ph - m("top") - m("bottom"),
       line_in = hp / 2 * 1.2 / 72, pt = hp / 2)
}

# The lines a figure's page spends besides the figure, for a height that
# fills the page (`fit`): the titles and footnotes (`titles`, `notes`, their lines as
# .page_band() makes them; a line longer than the body wraps, a cell of a
# line that has several taking its share), `running` lines of the header
# and footer, and the room the page keeps around them.  A line of the page
# is a little taller than the font says it is (LibreOffice and Word set a
# 9 pt Courier line at about 0.18 in, the font says 0.15), so the count is in
# the lines .fig_page_size() takes, and a figure of the height it gives, with
# the page's usual titles, footnotes, header and footer, still leaves them on
# the one page.
.fig_fit_lines <- function(titles, notes, pg, running = 0L, notes_width = NULL) {
  b <- .fig_body_in(pg)
  per_line <- function(w) w / (0.6 * b$pt / 72)
  count <- function(bands, w) {
    chars <- per_line(w)
    sum(vapply(bands, function(v) {
      v <- as.character(unlist(v))
      max(1, ceiling(nchar(v) / (chars / max(length(v), 1L))))
    }, 1))
  }
  # (the footnotes stand as wide as the figure, the titles as wide as the page's body)
  1.2 * (count(titles, b$width) + count(notes, notes_width %||% b$width) + running) + 1.2
}
