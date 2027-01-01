# The automatic column header of a table report

The cells of the header the template makes for the report's own
arguments (the columns it is split by, `worst_var`, `event_count`,
`ref_group`, `total`): what `col_header` is when it is absent or `~`. A
template's own default header (a child template's) is that header while
it has a line for each column of the report; one that has not gives way
to the automatic header. Read from the template, no data needed.

## Usage

``` r
tfl_col_header_auto(report, template = NULL, study = NULL)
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

A data frame of eight text columns (`line`, `cols`, `span`, `text`,
`align`, `bold`, `border_top`, `border_bottom`), `NA` where a cell sets
none. Attribute `"lines"`: a data frame (`line`, `variable`), the column
variable each line stands for (`NA` for none; `risk_diff` for the risk
difference's line); the same answer the check of an edited header gives.
Attribute `"keys"`: the column variables of the table, outer first (what
`{col1}`, `{col2}` ... stand for; no `risk_diff`, no Total).

## See also

[`tfl_col_header_unedited()`](https://ichirio.github.io/tflspec/reference/tfl_col_header_unedited.md),
[`tfl_col_header_fit()`](https://ichirio.github.io/tflspec/reference/tfl_col_header_fit.md)

## Examples

``` r
report <- list(id = "T-1", kind = "table", template = list(
  name = "tflspec_v1/t_summary", population = "SAF", by = "TRT01A",
  continuous = "AGE"))
header <- tfl_col_header_auto(report, study = list(settings = list()))
header[, c("line", "cols", "span", "text")]
#>   line      cols span           text
#> 1    1 row_label <NA>           <NA>
#> 2    1   .values each          {col}
#> 3    2 row_label <NA> Characteristic
#> 4    2   .values each        (N={n})
```
