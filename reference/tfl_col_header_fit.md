# Fit an edited column header to a report's arguments

For an edited `col_header` and the report as it is now (its new
arguments): the header made to fit them. A line that remains keeps its
texts; a column variable with no line (a `by` added, `worst_var` or
`event_count` turned on) gets the automatic line, after the line of the
variable before it; the line of a variable that has gone is taken out;
the risk difference's cell is added when it is on and taken out when it
is off; cells on a column that is not on the page (a Total turned off)
are taken out. Lines are numbered again. A header that is absent or `~`
gives the automatic header of the new arguments.

## Usage

``` r
tfl_col_header_fit(report, template = NULL, study = NULL, was = NULL)
```

## Arguments

- report:

  A table report (a list as a report file reads, or its file).

- template:

  The template's name; `NULL` for the report's own.

- study:

  A study (as
  [`tfl_template_resolve()`](https://ichirio.github.io/tflspec/reference/tfl_template_resolve.md)
  takes it): a folder, a `study.yml` file, a plain list, or a study spec
  (what
  [`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md)
  gives).

- was:

  The report before the change (as `report` is given), or `NULL`. With
  it, when a column variable of `was` is no longer there, a column
  variable that two lines now name loses one of them: the line that is
  still exactly as an automatic header writes it (nothing of the user's
  in it), and when both or neither are, the line that belonged to the
  variable that has gone. The variable that has gone is named in
  `removed`. A header with two such lines on purpose is not touched
  while no variable goes.

## Value

A list: `header` (the cells, as
[`tfl_col_header_auto()`](https://ichirio.github.io/tflspec/reference/tfl_col_header_auto.md)
returns them, with the attributes `"lines"` and `"keys"`), `added` and
`removed` (the variables or columns whose line or cell was added or
taken out, in order).

## See also

[`tfl_col_header_auto()`](https://ichirio.github.io/tflspec/reference/tfl_col_header_auto.md),
[`tfl_col_header_unedited()`](https://ichirio.github.io/tflspec/reference/tfl_col_header_unedited.md)

## Examples

``` r
report <- list(id = "T-1", kind = "table", template = list(
  name = "tflspec_v1/t_summary", population = "SAF", by = "TRT01A",
  continuous = "AGE", col_header = list(
    list(line = "1", cols = "row_label", text = "Parameter"),
    list(line = "1", cols = ".values", span = "each", text = "{col}"))))
# a second column variable is added: the first one gets a line of its own
report$template$by <- c("TRT01A", "SEX")
fit <- tfl_col_header_fit(report, study = list(settings = list()))
fit$header[, c("line", "cols", "span", "text")]
#>   line      cols   span             text
#> 1    1 row_label   <NA>             <NA>
#> 2    1   .values TRT01A {col1}\n(N={n1})
#> 3    2 row_label   <NA>        Parameter
#> 4    2   .values   each            {col}
fit$added
#> [1] "TRT01A"
```
