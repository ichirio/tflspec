# Is a report's column header the automatic one?

TRUE when `col_header` is absent, `~`, or its cells equal the automatic
header of the report's current arguments; FALSE for an edited one.

## Usage

``` r
tfl_col_header_unedited(report, template = NULL, study = NULL)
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

## Value

`TRUE` or `FALSE`.

## See also

[`tfl_col_header_auto()`](https://ichirio.github.io/tflspec/reference/tfl_col_header_auto.md),
[`tfl_col_header_fit()`](https://ichirio.github.io/tflspec/reference/tfl_col_header_fit.md)

## Examples

``` r
report <- list(id = "T-1", kind = "table", template = list(
  name = "tflspec_v1/t_summary", population = "SAF", by = "TRT01A",
  continuous = "AGE"))
study <- list(settings = list())
tfl_col_header_unedited(report, study = study)
#> [1] TRUE
# with a header of your own
report$template$col_header <- list(
  list(line = "1", cols = "row_label", text = "Arm"),
  list(line = "1", cols = ".values", span = "each", text = "{col}"))
tfl_col_header_unedited(report, study = study)
#> [1] FALSE
```
