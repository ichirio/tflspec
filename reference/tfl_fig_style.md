# The figure style standard

Every look-and-feel value of a figure – font sizes, line widths, tick
lengths, reference lines, the censor mark, colour palettes, event
markers, the output size – in one catalog, so every figure of a study
looks the same, whoever (or whatever) writes its code. The figure
designer's templates take their defaults from it, and
[`tfl_fig_setup_code()`](https://ichirio.github.io/tflspec/reference/tfl_fig_setup_code.md)
writes it into a helper script for figure programs written by hand.

## Usage

``` r
tfl_fig_style()

tfl_fig_style_template(path)

tfl_read_fig_style(path)
```

## Arguments

- path:

  A workbook.

## Value

`tfl_fig_style()` and `tfl_read_fig_style()`: a list of three data
frames; `tfl_fig_style_template()`: `path`, invisibly.

## Details

The built-in catalog is taken from the sample programs the generators
were built from. A company keeps its own in a workbook: write the
built-in one with `tfl_fig_style_template()`, edit it, read it with
`tfl_read_fig_style()` and set it with
`options(tflspec.fig_style = tfl_read_fig_style(path))`.

- `settings` (`type`, `key`, `value`): one value per key; `type` blank
  applies to every figure, a figure type (`km`, `waterfall`, `swimmer`,
  `forest`, `trend`, `box`) to that type (and wins over the blank row).
  A key the style has no row of takes the built-in row.

- `colours` (`palette`, `value`, `colour`): a palette whose rows name a
  data `value` colours that value (`response`: CR, PR ...); one whose
  `value` is blank is used in order (`treatment`): **the order of its
  rows is the arms' colour order** – the first row colours the first arm
  (its code list's first value), and so on. The built-in `treatment`
  palette is Okabe-Ito's, in a colour-blind-safe order (`#0072B2`,
  `#D55E00`, `#009E73`, `#CC79A7`, `#E69F00`, `#56B4E9`); more arms than
  rows repeat the colours, with a warning, and
  [`tfl_check_fig()`](https://ichirio.github.io/tflspec/reference/tfl_fig_setup_code.md)
  says which arms share one.

- `settings` `treatment_shapes` / `treatment_linetypes` (optional, blank
  by default): the arms' point shapes (`16, 17, 15`) and line types
  (`solid, dashed, dotted`) in the same order, for print in black and
  white; a designed figure that colours by the arms maps them too.

- `settings` `axis_title_width` (`50`): the number of characters after
  which an axis title wraps onto a new line, at the spaces between
  words; the default of a figure template's `axis_title_width` and of a
  designed figure's (its `plot` setting `axis_title_width`; `!unset`
  there: no wrap). The program shows the wrapped title.

- `markers` (`marker`, `shape`, `fill`, `colour`, `size`): event markers
  by label (a swimmer event named `Death` takes the `Death` row) and the
  figures' own symbols (`censor`, `assessment`).

## Examples

``` r
style <- tfl_fig_style()
subset(style$settings, type %in% "km", c(key, value))
#>                  key                      value
#> 28      censor_shape                       plus
#> 29       censor_size                          3
#> 30     censor_stroke                        0.6
#> 31   median_linetype                     dashed
#> 32     median_colour                     grey50
#> 33 median_line_width                        0.3
#> 34              y_by                        0.2
#> 35        risk_title Number of Patients at Risk
#> 36       risk_height                      0.167
#> 37    risk_text_size                        3.5
#> 38             width                       8.33
#> 39            height                       4.79
# A company's own copy: write the workbook, edit it in Excel, read it back
if (requireNamespace("writexl", quietly = TRUE)) {
  path <- tfl_fig_style_template(tempfile(fileext = ".xlsx"))
  old <- options(tflspec.fig_style = tfl_read_fig_style(path))
  print(head(tfl_fig_style()$colours))
  options(old)
  unlink(path)
}
#>     palette value  colour                                      note
#> 1 treatment  <NA> #0072B2 the arms in order: the first arm's colour
#> 2 treatment  <NA> #D55E00                                      <NA>
#> 3 treatment  <NA> #009E73                                      <NA>
#> 4 treatment  <NA> #CC79A7                                      <NA>
#> 5 treatment  <NA> #E69F00                                      <NA>
#> 6 treatment  <NA> #56B4E9                                      <NA>
```
