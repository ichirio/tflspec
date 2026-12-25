# Basic normal-path tests of chapter 3 requirements "arguments and defaults are
# the table's" (functional spec 03-series-tflspec-v1.md, tables "<template>'s
# arguments"): each template's arguments by name and order, which are
# required, and the defaults that are plain values.  A default that is the
# series' (`!series`) or a list or text of the template's own is not repeated.
# Fictional data only: none is read.

rba_check <- function(tpl, names, required, defaults) {
  a <- tfl_arg_defs(template = paste0("tflspec_v1/", tpl))
  a <- a[a$name != "...", , drop = FALSE]
  expect_identical(a$name, names)
  expect_identical(a$name[a$required], required)
  for (n in names(defaults)) {
    d <- a$default[[match(n, a$name)]]
    expect_identical(as.character(unlist(d)), as.character(defaults[[n]]), info = paste(tpl, n))
  }
}

test_that("SR0742 t_summary: the arguments, the required ones and the plain defaults are the table's", {
  rba_check("t_summary",
    c("from", "population", "where", "by", "page_by", "page_heading", "continuous", "categorical", "total", "total_label", "missing_row", "missing_label", "col_header_n_data", "denominator", "analysis_ids", "statistics", "formats", "labels", "value_labels", "nest", "cells", "count_cell", "col_header", "col_header_values", "max_rows", "empty_text"),
    c("population", "by"),
    list(from = "ADSL", missing_row = TRUE, col_header_n_data = "adsl_sub"))
})

test_that("SR0760 t_hierarchy: the arguments, the required ones and the plain defaults are the table's", {
  rba_check("t_hierarchy",
    c("population", "where", "subject_where", "from", "subject_from", "by", "hierarchy", "any_row", "total", "page_by", "page_heading", "missing_label", "total_label", "event_count", "sort_by", "col_header_n_data", "denominator", "min_pct", "min_pct_in", "analysis_ids", "formats", "ref_group", "compare", "risk_diff_method", "conf_level", "worst_var", "worst_levels", "any_row_label", "col_header", "col_header_values", "sort_column", "count_cell", "risk_diff_cell", "empty_text", "max_rows"),
    c("by"),
    list(from = "ADAE", subject_from = "ADSL", any_row = TRUE, event_count = FALSE, sort_by = "frequency", col_header_n_data = "adsl_sub", min_pct = 0, min_pct_in = "any", risk_diff_method = "newcombe"))
})

test_that("SR0777 t_shift: the arguments, the required ones and the plain defaults are the table's", {
  rba_check("t_shift",
    c("population", "where", "subject_where", "from", "subject_from", "by", "baseline", "post", "param_var", "missing_row", "missing_label", "baseline_total", "post_total", "total", "col_header_n_data", "denominator", "analysis_ids", "formats", "value_labels", "col_header", "col_header_values", "baseline_total_label", "total_label", "count_cell", "page_heading", "empty_text"),
    c("by"),
    list(from = "ADLB", subject_from = "ADSL", baseline = "BNRIND", post = "ANRIND", param_var = "PARAMCD", missing_row = TRUE, baseline_total = TRUE, post_total = FALSE, col_header_n_data = "adsl_sub"))
})

test_that("SR0794 l_records: the arguments, the required ones and the plain defaults are the table's", {
  rba_check("l_records",
    c("population", "where", "subject_where", "from", "subject_from", "subject_vars", "sort", "columns", "by", "by_break", "by_heading", "empty_text", "max_rows", "formats"),
    c("from", "columns"),
    list(subject_from = "ADSL", by_break = "page"))
})

test_that("SR0806 f_km_fn: the arguments, the required ones and the plain defaults are the table's", {
  rba_check("f_km_fn",
    c("from", "subject_from", "param", "population", "where", "subject_where", "by", "time_unit", "time", "censor", "formats", "x_label", "y_label", "axis_title_width", "x_breaks", "x_min", "x_max", "y_breaks", "y_min", "y_max", "legend_position", "legend_title", "legend_n", "colours", "shapes", "linetypes", "ref_x", "ref_y"),
    c("param", "population", "by"),
    list(from = "ADTTE", subject_from = "ADSL", y_label = "Survival Probability", legend_position = "bottom", legend_n = TRUE))
})

test_that("SR0820 f_km: the arguments, the required ones and the plain defaults are the table's", {
  rba_check("f_km",
    c("from", "subject_from", "param", "by", "population", "time_unit", "where", "subject_where", "time", "censor", "conf_level", "conf_type", "y_type", "colours", "linetypes", "shapes", "censor_mark", "median_line", "conf_band", "x_breaks", "x_min", "x_max", "y_min", "y_max", "y_breaks", "ref_x", "ref_y", "y_percent", "x_label", "y_label", "axis_title_width", "legend_position", "legend_inside", "legend_title", "legend_n", "risktable", "risktable_stats", "risktable_labels", "summary_stats", "ref_group", "compare", "ties", "strata", "formats", "summary_position", "summary_labels"),
    c("param", "by", "population"),
    list(from = "ADTTE", subject_from = "ADSL", y_type = "survival", censor_mark = TRUE, median_line = FALSE, conf_band = "none", y_min = 0, y_max = 1, y_percent = FALSE, legend_position = "bottom", legend_inside = "top_right", legend_n = FALSE, risktable = TRUE, ties = "efron"))
})

test_that("SR0834 f_forest_hr: the arguments, the required ones and the plain defaults are the table's", {
  rba_check("f_forest_hr",
    c("from", "subject_from", "param", "population", "where", "subject_where", "by", "ref_group", "compare", "compare_layout", "conditions", "subgroup_vars", "strata", "time", "censor", "conf_level", "formats", "subgroup_labels", "overall_label", "heading", "favours", "x_label", "x_breaks", "x_min", "x_max", "ref_x", "size_by_n", "bold_headings", "n_text", "n_by_arm", "ties", "hr_header", "hr_cell", "min_events", "axis_title_width"),
    c("param", "by", "ref_group"),
    list(from = "ADTTE", subject_from = "ADSL", compare_layout = "colours", overall_label = "All subjects", size_by_n = FALSE, bold_headings = FALSE, n_text = TRUE, ties = "efron"))
})

test_that("SR0853 sample_km_fn: the arguments, the required ones and the plain defaults are the table's", {
  rba_check("sample_km_fn",
    c("from", "subject_from", "param", "by", "population", "time_unit", "where", "subject_where", "time", "censor", "conf_level", "conf_type", "y_type", "colours", "linetypes", "censor_mark", "median_line", "conf_band", "x_breaks", "x_label", "y_label", "legend_position", "legend_inside", "legend_title", "risktable", "risktable_stats", "risktable_labels"),
    c("by"),
    list(from = "ADTTE", subject_from = "ADSL", param = "OS", y_type = "survival", censor_mark = TRUE, median_line = FALSE, conf_band = "none", legend_position = "bottom", legend_inside = "top_right", risktable = TRUE))
})
