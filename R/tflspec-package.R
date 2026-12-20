#' tflspec: Excel specifications for tables, listings and figures
#'
#' Reads study specifications written in Excel and turns them into what a
#' clinical TFL report is made of: ARD-based tables (`ard_*()`, `table_plan()` /
#' `plan_*()`, `tfl_table_spec()` / `tfl_read_report_spec()`) and figure code
#' (the figure design, [tfl_fig_design_code()]).  Rendering to RTF is rtfreporter's job;
#' this package decides *what* goes on the page.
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
