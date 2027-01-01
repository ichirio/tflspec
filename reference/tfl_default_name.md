# The default name of a new object of a report

The name a screen and the AI kit give an object a person adds to a
report, so that both give the same: a data row
`<dataset, lower case>_sub` (`adsl_sub`; `adsl_sub2`, `adsl_sub3` ...
when the report has it), a new object `<kind>_<n>` (`plot_1`, `model_1`,
`value_1`; a kind tflspec does not know, `obj_<n>`), the first `<n>` the
report does not have. An ARD item's is the program's, made from its
`id`; a stage's result is `plan` (a table's or a listing's content),
`content` (a figure's) and `doc` (the page).

## Usage

``` r
tfl_default_name(output, kind, from = NULL, id = NULL)
```

## Arguments

- output:

  A report
  ([`tfl_read_output()`](https://ichirio.github.io/tflspec/reference/tfl_read_output.md)).

- kind:

  `"data"`, `"ard"`, `"plan"`, `"content"`, `"doc"`, or the kind of a
  new object (`"plot"`, `"model"`, `"value"`, `"object"`; another:
  `obj`).

- from:

  A data row's: what it is made from (`"ADSL"`, a data above).

- id:

  An ARD item's: its id (the ARS analysis id).

## Value

The name, a string.

## See also

[`tfl_output_objects()`](https://ichirio.github.io/tflspec/reference/tfl_output_objects.md)

## Examples

``` r
out <- tfl_output("T-1", "table", template = NULL)
tfl_default_name(out, "data", from = "ADSL")
#> [1] "adsl_sub"
tfl_default_name(out, "plot")
#> [1] "plot_1"
tfl_default_name(out, "model")
#> [1] "model_1"
tfl_default_name(out, "something")
#> [1] "obj_1"
```
