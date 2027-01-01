# Where a report uses one of its objects: can it be deleted

The uses of one object of a report
([`tfl_output_objects()`](https://ichirio.github.io/tflspec/reference/tfl_output_objects.md)):
each field that names it and each piece of R code that reads it. No row:
nothing uses it, it can be deleted.

## Usage

``` r
tfl_output_object_uses(output, name, study = NULL)
```

## Arguments

- output:

  A report
  ([`tfl_read_output()`](https://ichirio.github.io/tflspec/reference/tfl_read_output.md)).

- name:

  The object's name (`adsl_sub`, `km`), or an analysis item's id.

- study:

  The study, or `NULL` (as
  [`tfl_output_objects()`](https://ichirio.github.io/tflspec/reference/tfl_output_objects.md)).

## Value

A data frame, one row a use: `name` (as written there), `stage`,
`where`, `item`, `arg`, `how` (`ref` or `r`).

## See also

[`tfl_output_objects()`](https://ichirio.github.io/tflspec/reference/tfl_output_objects.md),
[`tfl_output_rename()`](https://ichirio.github.io/tflspec/reference/tfl_output_rename.md)

## Examples

``` r
out <- tfl_output("F-1", "figure", template = NULL, content = list(
  tfl_plot("km", list(tfl_item("ggsurvfit", list(x = "fit")))),
  tfl_plot("risk", list(tfl_item("tfl_risk_panel", list(fit = "fit")))),
  tfl_item("wrap_plots", list(plots = list("km", "risk")))))
tfl_output_object_uses(out, "risk")
#>   name   stage      where       item   arg how
#> 1 risk content content[3] wrap_plots plots ref
```
