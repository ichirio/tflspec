# The legend positions and the theme terms a figure script writes (the
# figure designer and the spec engine use them).

pp_q_legends <- c("none", "right", "bottom", "top", "inside", "inside_tl", "inside_br", "inside_bl")

# Theme terms of a preset (shared with the engine).
pp_theme_lines <- function(theme = "boxed", base_size = NULL, opt = NULL) {
  # sizes and line widths come from the figure style standard (tfl_fig_style()),
  # or from `opt(key)` -- a plot's own options -- when the caller has them
  if (is.null(opt)) {
    d <- pp_default_options()
    opt <- function(k) d[[k]]
  }
  o <- opt
  bs <- base_size %||% o("base_size")
  text_sizes <- paste0(
    "  axis.title        = element_text(size = ", o("axis_title_size"), "),
",
    "  axis.text         = element_text(size = ", o("axis_text_size"), "),
",
    "  legend.text       = element_text(size = ", o("legend_text_size"), "),
",
    "  legend.key.size   = unit(", o("legend_key_size"), ", \"lines\"),
")
  switch(theme,
    boxed = c(
      sprintf("theme_minimal(base_size = %s)", bs),
      paste0("theme(
", text_sizes,
             "  panel.border      = element_rect(colour = \"black\", fill = NA, linewidth = ", o("panel_border_width"), "),
",
             "  panel.grid        = element_blank(),
",
             "  axis.ticks        = element_line(linewidth = ", o("tick_width"), "),
",
             "  axis.ticks.length = unit(", o("tick_length"), ", \"mm\")
)")
    ),
    L_axis = c(
      sprintf("theme_minimal(base_size = %s)", bs),
      paste0("theme(
", text_sizes,
             "  panel.grid = element_blank(),
",
             "  axis.line  = element_line(colour = \"black\", linewidth = ", o("axis_line_width"), "),
",
             "  axis.ticks = element_line(linewidth = ", o("axis_line_width"), ")
)")
    ),
    minimal = sprintf("theme_minimal(base_size = %s)", bs),
    classic = sprintf("theme_classic(base_size = %s)", bs),
    stop("Unknown theme: ", theme, call. = FALSE)
  )
}

pp_q_legend <- function(legend, title_blank = TRUE) {
  if (!legend %in% pp_q_legends) {
    stop("`legend` must be one of: ", paste(pp_q_legends, collapse = ", "), call. = FALSE)
  }
  out <- if (legend == "none") {
    'theme(legend.position = "none")'
  } else if (grepl("^inside", legend)) {
    pos <- if (legend == "inside") "inside_tr" else legend
    j <- pp_inside_just[[pos]]
    sprintf(paste0("theme(\n",
                   "  legend.position        = \"inside\",\n",
                   "  legend.position.inside = %s,\n",
                   "  legend.justification   = %s,\n",
                   "  legend.background      = element_rect(colour = \"black\", fill = \"white\", linewidth = 0.3)",
                   # the legend's title in the same theme()
                   if (title_blank) ",\n  legend.title           = element_blank()",
                   "\n)"),
            vec_code(abs(j - 0.02)), vec_code(j))
  } else if (title_blank) {
    sprintf('theme(legend.position = "%s", legend.title = element_blank())', legend)
  } else {
    sprintf('theme(legend.position = "%s")', legend)
  }
  out
}
