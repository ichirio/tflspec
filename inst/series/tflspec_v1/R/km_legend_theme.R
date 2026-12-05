#' The legend's place and look of KM curves
#'
#' tflspec#1097 settling test only (not for merge): km_hybrid's one helper,
#' for km_1's inside-legend derive (the corner's position and
#' justification, the box) and its `theme` card.  Returns the theme()
#' km_1's card writes.
#'
#' @param position bottom, right, top, inside or none.
#' @param inside The corner of an inside legend: top_right, top_left,
#'   bottom_right or bottom_left.
#' @param title The legend's title; empty for none.
#' @return A ggplot2 theme.
#' @section tflspec:
#' ```yaml
#' label: {en: "Legend (KM)"}
#' description: "The legend's place, an inside legend's corner and box, and its title shown or not."
#' figure: theme
#' stage: finishing
#' rank: 701
#' args:
#'   position: {type: "enum[bottom|right|top|inside|none]"}
#'   inside: {type: "enum[top_right|top_left|bottom_right|bottom_left]"}
#'   title: {type: string}
#' ```
km_legend_theme <- function(position = "bottom", inside = "top_right", title = NULL) {
  th <- list(legend.position = position)
  if (identical(position, "inside")) {
    corner <- list(top_right = c(0.98, 0.98, 1, 1), top_left = c(0.02, 0.98, 0, 1),
                   bottom_right = c(0.98, 0.02, 1, 0), bottom_left = c(0.02, 0.02, 0, 0))[[inside]]
    th <- c(th, list(legend.position.inside = corner[1:2], legend.justification = corner[3:4],
                     legend.background = ggplot2::element_rect(colour = "black", fill = "white",
                                                               linewidth = 0.3)))
  }
  th$legend.title <- if (length(title)) ggplot2::element_text() else ggplot2::element_blank()
  do.call(ggplot2::theme, th)
}
