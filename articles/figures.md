# Figures

A figure is a report on one of the series’ figure templates, with its
arguments, as a table is. Its content is function calls (`content:`, one
item a call: `ggplot`, `geom_line`, `scale_colour_tfl`, `labs` …), and
its program draws it with ggplot2 (and ggsurvfit / patchwork where an
item needs them). The program depends on those packages, not on tflspec:
it is the program a study keeps, to read and finish by hand.

``` r

library(tflspec)
```

## A ggplot2 script as content

[`tfl_fig_content_from_r()`](https://ichirio.github.io/tflspec/reference/tfl_fig_content_from_r.md)
reads a ggplot2 script into a figure’s content: each call of the plot an
item, every other line the data part.

``` r

code <- c(
  'pd <- position_dodge(width = 0.3)',
  'p <- ggplot(adlb_mean, aes(AVISITN, mean, colour = TRTA)) +',
  '  geom_line(position = pd) +',
  '  geom_errorbar(aes(ymin = mean - se, ymax = mean + se), width = 0.2, position = pd)',
  'ggsave("f_lab_mean.png", p, width = 16, height = 10, units = "cm", dpi = 300)')
x <- tfl_fig_content_from_r(code)
vapply(x$content, function(it) it$fn, "")
#> [1] "ggplot"        "geom_line"     "geom_errorbar" "rtfplot"
```

## One look for the study

[`tfl_fig_style()`](https://ichirio.github.io/tflspec/reference/tfl_fig_style.md)
holds every look-and-feel value of a study’s figures (fonts, palettes,
line widths, the legend); a study sets its own with
`options(tflspec.fig_style = tfl_read_fig_style(path))`, starting from
[`tfl_fig_style_template()`](https://ichirio.github.io/tflspec/reference/tfl_fig_style.md).
[`tfl_fig_setup_code()`](https://ichirio.github.io/tflspec/reference/tfl_fig_setup_code.md)
writes the same values as a setup script the figure programs source.

``` r

names(tfl_fig_style())
#> [1] "settings" "colours"  "markers"
```

A time on a figure’s axis is converted with named constants, not with
numbers in each program: `days_per_week`, `days_per_month` and
`days_per_year`. AVAL is converted from its unit, AVALU (`DAYS`,
`WEEKS`, `MONTHS` or `YEARS`; days when the data has no AVALU), by the
study helper `tte_time("months")`: one unit in the data, a unit not one
of them or two units stop the program. Another time is in days:
`mutate(TRTDURD = TRTDURD / days_per_week)`. The study’s setup sets
them;
[`tfl_fig_setup_code()`](https://ichirio.github.io/tflspec/reference/tfl_fig_setup_code.md)
defines each one that is not defined yet, with the values of
[`tfl_time_unit_days()`](https://ichirio.github.io/tflspec/reference/tfl_time_unit_days.md).

``` r

tfl_time_unit_days()
#>  days_per_week days_per_month  days_per_year 
#>         7.0000        30.4375       365.2500
```

## The older figure forms

The sheet-based figure spec (`tfl_fig_spec()`, `tfl_fig_code()`), the
quick figures, the Excel plot list, the designer’s whole-script figure
types and the figure designer are no longer in the package: the figure
types they drew are series templates.
