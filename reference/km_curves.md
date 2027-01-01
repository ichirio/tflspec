# Kaplan-Meier curves: the figure content of f_km_fn

The ggplot of the template `f_km_fn` (its content card `km_curves`): the
Kaplan-Meier curves of the template's model item `km_fit`, with censor
marks, each curve's legend entry with its N from the ARD's `BIGN`. The
colours, the censor mark and the theme are the figure style standard's
([`tfl_fig_style()`](https://ichirio.github.io/tflspec/reference/tfl_fig_style.md)).

## Usage

``` r
km_curves(km_fit, ard = NULL, params = list(), codelists = NULL)
```

## Arguments

- km_fit:

  The fit,
  `ggsurvfit::survfit2(survival::Surv(AVAL, CNSR == 0) ~ <by>, data = adtte_sub)`:
  CNSR 0 is the event, any other value a censoring.

- ard:

  The ARD with the subjects per group: the rows of
  `analysis_id == "BIGN"` (all rows when the ARD has no `analysis_id`),
  stat `n`, from `cards::ard_tabulate(variables = <by>)`. A level
  without such a row has no N in its legend. `NULL`: no N.

- params:

  The appearance params, a named list; an unset one takes its default:

  - `time_unit`: the unit the time is in, for the x axis's title
    (`"days"`); the data's step (`tte_time()`) has converted AVAL to it.

  - `x_label`: the x axis's title (`"Time ({time_unit})"`, the unit
    title-cased: `Time (Days)`); `{time_unit}` is filled.

  - `y_label`: the y axis's title (`"Survival Probability"`).

  - `axis_title_width`: the number of characters after which an axis
    title wraps onto a new line, at the spaces between words (`50`);
    `NULL`, `NA` or
    [`tfl_unset()`](https://ichirio.github.io/tflspec/reference/tfl_r.md):
    no wrap.

  - `x_breaks`, `y_breaks`: the breaks of the time axis and of the y
    axis (0 to 1); `NULL`: the time axis's by `time_unit` (every 3
    months, 4 weeks, 1 year or 7 days; a longer step when more than 12
    would be drawn), and the figure style's step.

  - `x_min`, `x_max`, `y_min`, `y_max`: where the axes start and end
    (the time axis starts at 0, the y axis is 0 to 1); `NULL`: those.
    Only what is shown: the estimates do not change. An axis that starts
    after 0 hides the start of the curves.

  - `legend_position`: `"inside"` (top right), `"bottom"`, `"right"`,
    `"top"` or `"none"`.

  - `legend_title`: the legend's title (`NULL`: none).

  - `legend_n`: `FALSE`: the legend's names without their N (`TRUE`).

  - `colours`, `shapes`, `linetypes`: each group's curve colour, censor
    mark shape and line type, named by the group (`NULL`: the palette,
    the figure style's mark, solid).

  - `ref_x`, `ref_y`: the times and the y values of reference lines
    drawn in the figure style's reference line (`NULL`: none).

- codelists:

  The report's code lists, each a variable's labels named by their codes
  (`list(TRT01A = c(A = "Drug X", P = "Control"))`): the groups are
  shown by their labels (tfl_code_labels()). `NULL`: the program's
  `cl_<variable>`, else the codes.

## Value

A ggplot.

## See also

[`forest_hr()`](https://ichirio.github.io/tflspec/reference/forest_hr.md)

## Examples

``` r
adtte <- data.frame(AVAL = c(5, 8, 12, 20, 3, 9, 15, 30), CNSR = c(0, 1, 0, 0, 0, 0, 1, 1),
                    ARM = rep(c("A", "B"), each = 4))
fit <- ggsurvfit::survfit2(survival::Surv(AVAL, CNSR == 0) ~ ARM, data = adtte)
bign <- cards::ard_tabulate(adtte, variables = "ARM")
km_curves(fit, bign, list(time_unit = "months"))
```
