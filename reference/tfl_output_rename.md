# Rename an object of a report

A report with one of its objects renamed: the object's own name (a data
row's `id`, an objects sheet's id, a figure's plot or data step) and
every field that names it – a data row's `from` and `subjects_in`, an
analysis's `data` and `denominator`, a table's `data: {object:}`, a
figure's object arguments (`ggsurvfit`'s `x`, `data`, `fit`) and
`wrap_plots`'s `plots`, a template's argument that names a data. An
analysis item's name is its stage's default, made from its `id`:
renaming the item changes its `id` (and an item's `parent` that names
it), and its R name follows. R code that reads the name (a `where`, a
`derive`, an `!r`) is not changed: it is listed, to change by hand; a
text that says an analysis id (a content filter on `analysis_id`) is not
found.

## Usage

``` r
tfl_output_rename(output, old, new, study = NULL)
```

## Arguments

- output:

  A report
  ([`tfl_read_output()`](https://ichirio.github.io/tflspec/reference/tfl_read_output.md)).

- old, new:

  The object's name and its new name, as the SPEC writes them.

- study:

  The study, or `NULL` (as
  [`tfl_output_objects()`](https://ichirio.github.io/tflspec/reference/tfl_output_objects.md)).

## Value

The report, renamed. Its attribute `r_uses`: the R code that still says
the old name (the rows of
[`tfl_output_object_uses()`](https://ichirio.github.io/tflspec/reference/tfl_output_object_uses.md)
whose `how` is `r`).

## Details

Stops for a name the report cannot change (`fixed` in
[`tfl_output_objects()`](https://ichirio.github.io/tflspec/reference/tfl_output_objects.md):
the template's, the program's), a new name another object has, and a new
name its kind does not take (a data row's: lower case letters, digits,
`_` and `.`, a letter first; a plot's: letters, digits and `_`, a letter
first, not a function's name).

## See also

[`tfl_output_objects()`](https://ichirio.github.io/tflspec/reference/tfl_output_objects.md),
[`tfl_output_object_uses()`](https://ichirio.github.io/tflspec/reference/tfl_output_object_uses.md)

## Examples

``` r
out <- tfl_output("F-1", "figure", template = NULL, content = list(
  tfl_plot("km", list(tfl_item("ggsurvfit", list(x = "fit")))),
  tfl_plot("risk", list(tfl_item("tfl_risk_panel", list(fit = "fit")))),
  tfl_item("wrap_plots", list(plots = list("km", "risk")))))
r <- tfl_output_rename(out, "km", "km_os")
r$content[[3]]$args$plots
#> [[1]]
#> [1] "km_os"
#> 
#> [[2]]
#> [1] "risk"
#> 
```
