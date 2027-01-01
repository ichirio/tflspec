# Rates by group beside the risk difference: the figure content of f_rate_plot

The ggplot of the template `f_rate_plot` (its content card `rate_plot`):
a row a term (a value of a variable, or a condition). At the left the
row's name, then a figure with each group's percentage of subjects as a
point, then a figure with the risk difference of two groups as a point
and its confidence interval as a line, a dashed line at 0, and at the
right text columns (each group's n/N, the difference and its interval).
The rows are those of the ARD (the percentage rows' `analysis_id` is
`RATE`, or each row's id, and the difference rows' `RD_RATE`, or
`RD_<id>`); `BIGN` names the groups. The Total, when the ARD has it, is
not drawn. Nothing is counted here: n, N, the percentages and the
differences are the ARD's. More rows than `max_rows` are split over
pages, on the same axes (the value is then a list of plots, a page
each). A page with fewer rows than `max_rows` (the last of several, or
the only one) has its figures only as high as its rows, a row as high as
on a full page, the room left empty below.

## Usage

``` r
rate_plot(ard, params = list(), codelists = NULL)
```

## Arguments

- ard:

  The ARD of the template.

- params:

  The appearance params, a named list; an unset one takes its default:

  - `row_var`: the variable whose values are the rows (`NULL`: the rows
    are conditions, named by `row_ids`).

  - `row_ids`: the conditions' ids, in the order written.

  - `row_labels`: the rows' text by the value (`row_var`) or by the id.

  - `ref_group`: the control group of the differences (`NULL`: the group
    that is not compared, with the ARD's one comparison).

  - `compare`: the groups compared with it, each one's difference (the
    group minus the control group) in the right figure; several are
    drawn each in its group's colour and marker shape, a text column
    each (`NULL`: the comparisons the ARD has, a column `compare` of its
    difference rows).

  - `sort_by`: `"risk_diff"` (the largest difference first; a row with
    no estimable difference last) or `"none"` (the order given).

  - `max_rows`: the most rows a page holds (`16`).

  - `heading`: the heading of the row labels.

  - `n_by_arm`: the groups whose n/N is a text column.

  - `risk_diff_text`, `risk_diff_cell`, `risk_diff_header`: the
    difference as a text column.

  - `rate_label`, `risk_diff_label`: the axes' titles.

  - `favours`: two labels under the right axis, left and right of 0. A
    difference is the compared group minus the control group: right of 0
    the compared group has more subjects, left of 0 fewer. For adverse
    events the control group's name is the right one
    (`c("Favours Drug A", "Favours Placebo")`).

  - `rate_max`, `rate_breaks`, `risk_diff_min`, `risk_diff_max`,
    `risk_diff_breaks`: the axes (percentages).

  - `widths`: the widths of the row labels, the left and the right
    figure as a ratio (`NULL`: the row labels as wide as the longest
    name, the figures share the rest).

  - `axis_title_width`, `colours`, `shapes`, `legend_position`,
    `legend_title`, `legend_n`, `conf_level`, `empty_text`.

- codelists:

  The report's code lists (the groups by their labels).

## Value

A ggplot (a patchwork of four parts), or a list of them, a page each.

## See also

[`forest_hr()`](https://ichirio.github.io/tflspec/reference/forest_hr.md)

## Examples

``` r
if (requireNamespace("patchwork", quietly = TRUE)) {
  # two events in two groups of 50; the intervals are made up
  arm <- c("Drug X", "Control"); ae <- c("Nausea", "Rash")
  n <- c(12, 5, 8, 9); d <- (n[c(1, 3)] - n[c(2, 4)]) / 50
  ard <- data.frame(
    analysis_id = rep(c("BIGN", "RATE", "RD_RATE"), c(2, 8, 6)),
    group1 = "TRT01A",
    group1_level = c(NA, NA, rep(arm, 2, each = 2), rep(NA, 6)),
    variable = rep(c("TRT01A", "AEDECOD"), c(2, 14)),
    variable_level = c(arm, rep(ae, each = 4), rep(ae, each = 3)),
    stat_name = c("n", "n", rep(c("n", "p"), 4),
                  rep(c("estimate", "conf.low", "conf.high"), 2)),
    stat = c(50, 50, rbind(n, n / 50), rbind(d, d - 0.15, d + 0.15)))
  g <- rate_plot(ard, list(row_var = "AEDECOD", ref_group = "Control"))
  f <- tempfile(fileext = ".pdf")
  ggplot2::ggsave(f, g, width = 9.5, height = 4)
  unlink(f)
}
```
