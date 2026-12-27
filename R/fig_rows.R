# ---- the parts a figure of rows shares ---------------------------------------------
#
# A figure with a row a term (the forest plot, the rate plot) puts the row
# places, the text columns beside the rows, the reference line, the interval
# lines (with an arrow where one runs past the axis) and the "favours" labels
# in the same way.  These functions are those parts: each takes the place of
# the reference line and the kind of the axis (linear or log) as arguments, so
# one drawing serves a hazard ratio (reference 1, log) and a difference
# (reference 0, linear).  They read no ARD and count nothing.

# The y places of `n` rows, the first row highest (n, n - 1, ..., 1)
.fig_row_y <- function(n) rev(seq_len(n))

# Text columns beside the rows, each as wide as its widest cell (a mono font):
# `cols` a named list of character vectors, one cell a row; the name is the
# column's heading.  Gives the rows' text (the columns joined by two spaces)
# and the heading's text over them, as list(rows =, heading =, widths =).
# `pad_to`: the widths of the columns of other figures, so that all are as
# wide as the widest
.fig_text_columns <- function(cols, pad_to = NULL) {
  pad <- function(x, w) formatC(x, width = -w)
  w <- vapply(names(cols), function(k) max(nchar(c(k, cols[[k]]))), 0)
  if (length(pad_to) == length(w)) w <- pmax(w, pad_to)
  list(rows = do.call(paste, c(Map(pad, cols, w), sep = "  ")),
       heading = paste(unlist(Map(pad, names(cols), w)), collapse = "  "),
       widths = unname(w))
}

# The arrows of the intervals that go beyond the axis's ends `lim`: a row
# each, the last 4% of the axis up to the end (an interval that is wholly
# beyond an end is its arrow alone); `log` says the axis is a log axis
.fig_interval_arrows <- function(rows, lim, log = FALSE) {
  tr <- if (log) base::log else identity
  un <- if (log) base::exp else identity
  d <- (tr(lim[[2L]]) - tr(lim[[1L]])) * 0.04
  low <- which(rows$conf.low < lim[[1L]])
  high <- which(rows$conf.high > lim[[2L]])
  out <- data.frame(y = rows$y[c(low, high)],
                    x = rep(c(un(tr(lim[[1L]]) + d), un(tr(lim[[2L]]) - d)), c(length(low), length(high))),
                    xend = rep(lim, c(length(low), length(high))))
  # (rows that are drawn by group, a column `grp`: the arrow has its group)
  if ("grp" %in% names(rows)) out$grp <- rows$grp[c(low, high)]
  out
}

# The marks of the rows `pts` (columns estimate, conf.low, conf.high, y) on `g`:
# the reference line at `ref`, the interval lines, the points (`size_by_n`: by
# the column n_obs).  `opt` is pp_default_options("forest")'s reader
# (key, default).  `ref_more`: more reference lines, as the one at `ref`, a
# layer of their own (the forest plot's `ref_x`).
# `by_group` TRUE: the intervals and points are drawn by `pts$grp`, each group
# its own colour and marker shape (the caller adds the two scales, see
# .fig_group_style()); the points' shape is then the group's.  `all_groups` TRUE: the
# legend has a key for a group with no mark too (nothing could be estimated)
.fig_interval_layers <- function(g, pts, ref, opt, size_by_n = FALSE, ref_more = NULL, by_group = FALSE,
                                 all_groups = FALSE) {
  line_width <- as.numeric(opt("line_width", 0.5))
  shape <- pp_shape_code(opt("point_shape", "solid_square"))
  g <- g +
    ggplot2::geom_vline(xintercept = ref, linetype = opt("ref_linetype", "dashed"),
                        colour = opt("ref_line_colour", "grey50"),
                        linewidth = as.numeric(opt("ref_line_width", 0.5)))
  if (length(ref_more)) {
    g <- g + ggplot2::geom_vline(xintercept = ref_more, linetype = opt("ref_linetype", "dashed"),
                                 colour = opt("ref_line_colour", "grey50"),
                                 linewidth = as.numeric(opt("ref_line_width", 0.5)))
  }
  g <- g +
    ggplot2::geom_errorbar(if (by_group) {
      ggplot2::aes(xmin = .data$conf.low, xmax = .data$conf.high, colour = .data$grp)
    } else ggplot2::aes(xmin = .data$conf.low, xmax = .data$conf.high),
    orientation = "y", width = as.numeric(opt("errorbar_width", 0.25)),
    linewidth = line_width, na.rm = TRUE)
  g <- g + if (by_group && isTRUE(size_by_n)) {
    ggplot2::geom_point(ggplot2::aes(colour = .data$grp, shape = .data$grp, size = .data$n_obs), na.rm = TRUE,
                        show.legend = if (all_groups) TRUE else NA)
  } else if (by_group) {
    ggplot2::geom_point(ggplot2::aes(colour = .data$grp, shape = .data$grp),
                        size = as.numeric(opt("point_size", 2.5)), na.rm = TRUE,
                        show.legend = if (all_groups) TRUE else NA)
  } else if (isTRUE(size_by_n)) {
    ggplot2::geom_point(ggplot2::aes(size = .data$n_obs), shape = shape, na.rm = TRUE)
  } else {
    ggplot2::geom_point(shape = shape, size = as.numeric(opt("point_size", 2.5)), na.rm = TRUE)
  }
  if (isTRUE(size_by_n)) g <- g + ggplot2::scale_size_area(max_size = 4, guide = "none")
  g
}

# The colour of the text that carries a result a reader takes from a figure
# (the row names, the headings, the text columns, the "favours" texts): black,
# not the theme's grey that the axes' tick numbers keep.  One place for the
# forest plot and the rate plot
.fig_result_colour <- "black"

# The theme terms of a figure whose row names stand at the left axis and whose
# text columns at the right axis (a mono font)
.fig_result_text_theme <- function() {
  ggplot2::theme(axis.text.y.left = ggplot2::element_text(colour = .fig_result_colour, hjust = 0),
                 axis.text.y.right = ggplot2::element_text(colour = .fig_result_colour, hjust = 0, family = "mono"))
}

# The "favours" labels under an axis: `favours` (two texts) left and right of
# `ref`, at the row place `y`
.fig_favours_layer <- function(favours, ref, y, base_size) {
  ggplot2::annotate("text", x = c(ref, ref), y = y, label = paste0(c("", "  "), favours, c("  ", "")),
                    hjust = c(1, 0), size = base_size / ggplot2::.pt * 0.8, colour = .fig_result_colour)
}

# The arrows past the axis, drawn as `.fig_interval_arrows()` gives them
.fig_arrow_layer <- function(ends, line_width) {
  ggplot2::geom_segment(if ("grp" %in% names(ends)) {
    ggplot2::aes(x = .data$x, xend = .data$xend, y = .data$y, yend = .data$y, colour = .data$grp)
  } else ggplot2::aes(x = .data$x, xend = .data$xend, y = .data$y, yend = .data$y),
  data = ends, inherit.aes = FALSE, linewidth = line_width,
  arrow = grid::arrow(length = grid::unit(2, "mm")))
}

# The colour and the marker shape of each group of a figure that tells groups
# apart by both (several comparisons in a figure: the forest plot, the rate
# plot): a list `colours` and `shapes`, named by the groups.  `colours` and
# `shapes` (named by the group; or NULL) are the report's; a group they leave
# out has the figure style's `treatment` colour of its place, and the
# marker of its place in .fig_marker_shapes.
.fig_marker_shapes <- c(15L, 16L, 17L, 18L, 8L, 3L)
.fig_group_style <- function(groups, colours = NULL, shapes = NULL) {
  pal <- rep_len(unname(tfl_fig_palettes()[["treatment"]]), length(groups))
  col <- vapply(seq_along(groups), function(i) {
    v <- colours[[groups[[i]]]]
    if (is.null(v)) pal[[i]] else as.character(v)
  }, "")
  shp <- vapply(seq_along(groups), function(i) {
    v <- shapes[[groups[[i]]]]
    if (is.null(v)) .fig_marker_shapes[(i - 1L) %% length(.fig_marker_shapes) + 1L] else pp_shape_code(v, 16)
  }, 0)
  list(colours = stats::setNames(col, groups), shapes = stats::setNames(shp, groups))
}

# The width, in inches, of the widest of the texts `x` set in `size` points
# (`face` "plain" or "bold"), measured on a null device: a column of names or
# numbers is as wide as its widest cell, whatever the rows of a page hold
# (the default measure of .fig_digit_layout(); the summary table passes its own)
.fig_text_width_in <- function(x, size = 8, face = "plain") {
  x <- as.character(x[!is.na(x)])
  if (!length(x)) return(0)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  gp <- grid::gpar(fontsize = size, fontface = face)
  max(vapply(x, function(s) grid::convertWidth(grid::grobWidth(grid::textGrob(s, gp = gp)), "in",
                                               valueOnly = TRUE), 0))
}

# The "favours" labels under an axis, below its tick labels, left and right of
# `ref`: a layer drawn outside the panel (the plot clips off).  `at` is where
# `ref` sits across the panel, 0 to 1.
.fig_favours_below <- function(favours, at, base_size, panel_in = 4, drop_pt = 24) {
  size <- base_size * 0.8
  gap <- .fig_favours_gap(base_size)
  txt <- .fig_favours_text(favours, at, base_size, panel_in)
  one <- function(label, hjust, x) grid::textGrob(
    label, x = grid::unit(x, "npc") + grid::unit(if (hjust == 1) -gap else gap, "in"),
    y = grid::unit(0, "npc") - grid::unit(drop_pt, "pt"),
    hjust = hjust, vjust = 1, gp = grid::gpar(fontsize = size, lineheight = 0.9))
  ggplot2::annotation_custom(grid::gTree(children = grid::gList(
    one(txt[[1L]], 1, at), one(txt[[2L]], 0, at))),
    xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf)
}

# two characters' width: the clear gap between a favours text and the line
.fig_favours_gap <- function(base_size) 2 * .fig_text_width_in("x", base_size * 0.8)

# the two texts, each wrapped at its spaces to fit its half of the panel
# (`panel_in` inches wide, `at` across it) less the gap
.fig_favours_text <- function(favours, at, base_size, panel_in = 4) {
  size <- base_size * 0.8
  gap <- .fig_favours_gap(base_size)
  wrap <- function(label, room) {
    words <- strsplit(label, " ", fixed = TRUE)[[1L]]
    out <- character()
    cur <- ""
    for (w in words) {
      cand <- if (nzchar(cur)) paste(cur, w) else w
      if (nzchar(cur) && .fig_text_width_in(cand, size) > room) {
        out <- c(out, cur)
        cur <- w
      } else {
        cur <- cand
      }
    }
    paste(c(out, cur), collapse = "\n")
  }
  out <- list(wrap(favours[[1L]], max(at * panel_in - gap, 0.3)),
              wrap(favours[[2L]], max((1 - at) * panel_in - gap, 0.3)))
  # one text broken and the other not looks uneven: break both, at the space
  # that leaves the two lines the most alike in width
  if (any(grepl("\n", out, fixed = TRUE))) {
    out <- lapply(seq_along(out), function(i) {
      x <- out[[i]]
      words <- strsplit(favours[[i]], " ", fixed = TRUE)[[1L]]
      if (lengths(strsplit(x, "\n", fixed = TRUE)) > 2L || length(words) < 2L) return(x)
      cuts <- seq_len(length(words) - 1L)
      worst <- vapply(cuts, function(k) max(
        .fig_text_width_in(paste(words[seq_len(k)], collapse = " "), size),
        .fig_text_width_in(paste(words[-seq_len(k)], collapse = " "), size)), numeric(1))
      k <- cuts[which.min(worst)]
      paste(paste(words[seq_len(k)], collapse = " "), paste(words[-seq_len(k)], collapse = " "), sep = "\n")
    })
  }
  out
}
