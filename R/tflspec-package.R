#' tflspec: YAML specifications for tables, listings and figures
#'
#' Reads a study's specification, a folder of YAML files (the study, its data,
#' and one file per report), and writes the R programs that produce its tables,
#' listings and figures. For tables, analysis results data (ARD) are made with
#' 'cards' and 'cardx', laid out through a table plan and rendered as RTF by
#' 'rtfreporter'. Listings are rendered by 'rtfreporter' from the analysis
#' data. Figures are drawn with 'ggplot2' and its extension packages. The
#' programs run without 'tflspec'.
#'
#' @keywords internal
"_PACKAGE"

if (getRversion() >= "2.15.1") {
  utils::globalVariables(c(
    "x", "y", "poly_id", ".link_fill",
    "xmin", "xmax", "ymin", "ymax", ".node_fill",
    "label_x", "label_y", "label"
  ))
}
