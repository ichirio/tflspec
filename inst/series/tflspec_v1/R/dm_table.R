#' The plan of a demographics table
#'
#' tflspec#1097 evaluation only (not for merge): form 2's content, one
#' function for tflspec_summary's cards (table_plan, plan_labels,
#' plan_nest, plan_cells, plan_col_header, plan_paginate_rows).  Takes the
#' ARD of dm_ard() and returns the table's plan; the study's own cards
#' (its defaults.yml) are applied after it.
#'
#' @param ard The ARD (dm_ard()'s, normalized).
#' @param by The column variable(s).
#' @param labels The row label of each variable.
#' @param value_labels The label of each value of a variable.
#' @param nest A variable's rows under one level of another.
#' @param cells The rows of a continuous variable, label to cell template.
#' @param count_cell The cell template of a categorical count.
#' @param col_header The whole column header, one row a cell.
#' @param col_header_values What the header's tokens take.
#' @param max_rows The most rows a page holds.
#' @return A table_plan.
#' @section tflspec:
#' ```yaml
#' label: {en: "Demographics table", ja: "\u4eba\u53e3\u7d71\u8a08\u306e\u8868"}
#' description: "A demographics table's plan from its ARD: the groups across, a variable's rows down."
#' stage: mapping
#' rank: 20
#' args:
#'   by: {type: "list<column>"}
#'   labels: {type: "map<column,string>"}
#'   value_labels: {type: "map<column,r>"}
#'   nest: {type: "map<column,map<column,string>>"}
#'   cells: {type: "map<string,string>"}
#'   count_cell: {type: string}
#'   col_header: {type: "rows<line, cols, span, text>"}
#'   col_header_values: {type: "map<string,logical|string|r>"}
#'   max_rows: {type: number}
#' ```
dm_table <- function(ard, by, labels = NULL, value_labels = NULL, nest = NULL, cells = NULL,
                     count_cell = NULL, col_header = NULL, col_header_values = NULL,
                     max_rows = NULL) {
  plan <- table_plan(ard, cols = by, rows = c(group = "variable"))
  if (length(labels) || length(value_labels)) {
    plan <- plan_labels(plan, c(as.list(labels), value_labels))
  }
  if (length(nest)) plan <- plan_nest(plan, nest)
  # (an empty count_cell: the study's, its defaults.yml's plan_cells after)
  plan <- if (length(count_cell)) plan_cells(plan, continuous = cells, categorical = count_cell) else
    plan_cells(plan, continuous = cells)
  if (length(col_header)) plan <- plan_col_header(plan, header = col_header, values = col_header_values)
  if (length(max_rows)) plan <- plan_paginate_rows(plan, max_rows = max_rows, split = "group_safe")
  plan
}
