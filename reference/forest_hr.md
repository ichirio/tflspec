# Hazard ratio by subgroup: the figure content of f_forest_hr

The ggplot of the template `f_forest_hr` (its content card `forest_hr`):
a forest plot of the ARD's `HR` –
[`cardx::ard_regression()`](https://pharmaverse.github.io/cardx/reference/ard_regression.html)
of a Cox model, exponentiated, one per condition row (the rows tagged
`group1 = "subgroup"`, `group1_level = <subgroup>`,
`group2 = "subgroup_lvl"`, `group2_level = <level>`; the first, ALL/ALL,
the overall). A row a condition, in the ARD's order: the hazard ratio of
the compared arm and its interval, a dashed line at 1; a heading row
above each subgroup's levels. At the right: N (the model's subjects) and
the hazard ratio with its interval; an interval that cannot be estimated
is `NE`, a row with fewer events than `min_events` `NC`. The point, the
interval's line, the line at 1 and the theme are the figure style
standard's
([`tfl_fig_style()`](https://ichirio.github.io/tflspec/reference/tfl_fig_style.md),
its `forest` rows).

## Usage

``` r
forest_hr(ard, params = list(), codelists = NULL)
```

## Arguments

- ard:

  The ARD: the rows of `analysis_id == "HR"` (all rows when the ARD has
  no `analysis_id`), stats `estimate`, `conf.low`, `conf.high`, `n_obs`
  (and `n_event` for `n_by_arm`).

- params:

  The appearance params, a named list; an unset one takes its default:

  - `compare`: the arm or arms shown, each against the reference
    (`NULL`: every arm with an interval, all but the reference). An ARD
    of three groups or more holds a model of each pair, from the two
    groups' records.

  - `compare_layout`: how several comparisons are shown (one comparison:
    one figure, this does not apply): `"colours"` (the default) one
    panel, each comparison under the other in each row, in its own
    colour of the figure style's `treatment` palette and its own marker
    shape, a legend below that names the two groups compared, a line of
    text each; `"pages"` a figure for each comparison (a list of
    ggplots, a page each in the report), the same x axis; `"panels"` the
    comparisons' panels side by side, the row names once at the left,
    the same x axis. Too many comparisons or rows for a page (colours:
    more than 26 lines high; panels: more than 3 comparisons) stop with
    a message that names `"pages"`.

  - `subgroup_labels`: the headings, named by the subgroup
    (`list(SEX = "Sex")`; `NULL`: the common ADaM variables' labels,
    else the subgroup's name).

  - `overall_label`: the overall row's name (`"All subjects"`).

  - `heading`: the heading of the rows' names (`NULL`: none).

  - `favours`: two labels under the axis, left and right of 1
    (`c("Favours Drug X", "Favours Control")`; `NULL`: none).

  - `x_label`: the x axis's title (`NULL`: `Hazard Ratio (95% CI)`, the
    level of `conf_level`).

  - `x_breaks`: the x axis's breaks (`NULL`: ggplot2's).

  - `x_min`, `x_max`: where the x axis starts and ends. `NULL` for both:
    from the data, even about 1; for one: the other end's mirror
    about 1. Only what is shown: an interval that goes beyond an end has
    an arrow there, and its text does not change.

  - `ref_x`: the hazard ratios where more vertical reference lines are
    drawn, besides the one at 1, as that one (`NULL`: none).

  - `size_by_n`: `TRUE`: a point's size by its N (`FALSE`).

  - `bold_headings`: `TRUE`: the headings bold (`FALSE`).

  - `n_text`: `FALSE`: no N column (`TRUE`).

  - `n_by_arm`: arms whose events / subjects are shown, a column each
    (`NULL`: none).

  - `hr_header`: the heading of the hazard ratio's column (`NULL`:
    `HR (95% CI)`, the level of `conf_level`).

  - `hr_cell`: the hazard ratio's text, of `estimate`, `conf.low` and
    `conf.high` (`"{estimate:.2f} ({conf.low:.2f}, {conf.high:.2f})"`).

  - `min_events`: the smallest number of events of the comparison arm
    and the reference together for which a row's hazard ratio is shown;
    a row with fewer is `NC`, with its N (`NULL`: every row that can be
    estimated).

  - `conf_level`: the level of the intervals the ARD holds, which the
    column's heading and the x axis's title say (`0.95`: 95% CI).

  - `axis_title_width`: the number of characters after which the x
    axis's title wraps onto a new line, at the spaces between words
    (`50`); `NULL`, `NA` or
    [`tfl_unset()`](https://ichirio.github.io/tflspec/reference/tfl_r.md):
    no wrap.

- codelists:

  The report's code lists, each a variable's labels named by their
  codes: each subgroup's levels are shown by their labels, in its list's
  order, and the `n_by_arm` columns by their arms' labels
  (tfl_code_labels()). `NULL`: the program's `cl_<variable>`, else the
  codes.

## Value

A ggplot; for several comparisons with `compare_layout = "pages"` a list
of ggplots, with `"panels"` the panels put together (patchwork).

## See also

[`km_curves()`](https://ichirio.github.io/tflspec/reference/km_curves.md)

## Examples

``` r
set.seed(1)
d <- data.frame(AVAL = rexp(60, 0.1), CNSR = rbinom(60, 1, 0.3),
                ARM = rep(c("Control", "Drug X"), 30))
hr <- cardx::ard_regression(survival::coxph(survival::Surv(AVAL, CNSR == 0) ~ ARM, data = d),
                            exponentiate = TRUE)
forest_hr(hr, list(favours = c("Favours Drug X", "Favours Control")))
```
