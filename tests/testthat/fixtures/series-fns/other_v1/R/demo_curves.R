#' Curves of a second fictional series
#'
#' @param data The rows drawn.
#' @param strata The grouping variable.
#' @param risktable Whether the risk table is shown under the curves.
#' @param linewidth The curves' line width.
#' @return A ggplot.
#' @section tflspec:
#' ```yaml
#' label: {en: "Demo curves", ja: "\u30c7\u30e2\u66f2\u7dda"}
#' description: "Curves of the rows by a group (a second fictional series' function)."
#' figure: plot
#' stage: mapping
#' rank: 150
#' args:
#'   strata: {type: column, label: {en: "Groups", ja: "\u7fa4"}}
#'   risktable: {type: logical, label: {en: "Risk table", ja: "\u30ea\u30b9\u30af\u30c6\u30fc\u30d6\u30eb"}}
#' ```
#' @export
demo_curves <- function(data, strata, risktable = TRUE, linewidth = 0.5) {
  ggplot2::ggplot(data, ggplot2::aes(x = .data$AVAL, colour = .data[[strata]])) +
    ggplot2::stat_ecdf(linewidth = linewidth)
}
