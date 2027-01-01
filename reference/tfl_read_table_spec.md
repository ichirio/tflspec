# Read an ARD table definition from a workbook

Read an ARD table definition from a workbook

## Usage

``` r
tfl_read_table_spec(path, output_id = NULL)
```

## Arguments

- path:

  An `.xlsx` workbook (needs readxl) with the sheets of
  [`tfl_table_spec()`](https://ichirio.github.io/tflspec/reference/tfl_table_spec.md)
  (`study`, `tables`, `variables`, `cells`, `layout`, `columns`,
  `style`, `col_header`) and the report sheets. Any of them may be
  absent. A definition may be split over several workbooks (a sheet said
  once); it is an Excel workbook and nothing else.

- output_id:

  The report to narrow the workbook to. Rows with a blank `output_id`
  are the study's defaults and stay; a row naming this report replaces
  the default with the same key. `NULL` (default) reads the whole
  workbook; what needs one report —
  [`rtfreporter::table_plan()`](https://ichirio.github.io/rtfreporter/reference/table_plan.html),
  [`tfl_report()`](https://ichirio.github.io/tflspec/reference/tfl_report.md)
  — then takes a workbook of one report as it is and asks which of
  several.

## Value

An
[`tfl_table_spec()`](https://ichirio.github.io/tflspec/reference/tfl_table_spec.md).

## The table engine

The ARD functions and the plan are rtfreporter's:
[`help("ard-tables", package = "rtfreporter")`](https://ichirio.github.io/rtfreporter/reference/ard-tables.html).

## See also

[`tfl_table_spec()`](https://ichirio.github.io/tflspec/reference/tfl_table_spec.md)

## Examples

``` r
f <- system.file("extdata", "ard-spec", "DM.xlsx", package = "tflspec")
spec <- tfl_read_table_spec(f)
spec
#> <tfl_table_spec> for 1 report: DM
#>   study      rounding = sas
#>   tables       1 row
#>   variables    6 rows
#>   codelists    0 rows
#>   cells        5 rows
#>   digits       0 rows
#>   layout       1 row
#>   columns      2 rows
#>   style        1 row
#>   cell_styles   0 rows
#>   col_header   4 rows
#>   report       0 rows
#>   page         0 rows
#>   header       0 rows
#>   footer       0 rows
#>   titles       0 rows
#>   footnotes    0 rows
#>   tokens       0 rows
spec$tables
#>   output_id   cols             rows label stats value  sep sort sort_stat   na
#> 1        DM TRT01A group = variable  <NA>  <NA>  <NA> <NA> <NA>      <NA> <NA>
#>   col_header_values total total_position overall_label stat_groups stack
#> 1              <NA>  <NA>           <NA>          <NA>        <NA>  <NA>
#>   stack_sep stack_nest compare compare_by compare_position show_keys keep_where
#> 1      <NA>       <NA>    <NA>       <NA>             <NA>      <NA>       <NA>
#>   keep_any keep_parents content_more                             note
#> 1     <NA>         <NA>         <NA> Demographics, one column per arm
# narrowed to one report
tfl_read_table_spec(f, output_id = "DM")
#> <tfl_table_spec> for ‘DM’
#>   study      rounding = sas
#>   tables       1 row
#>   variables    6 rows
#>   codelists    0 rows
#>   cells        5 rows
#>   digits       0 rows
#>   layout       1 row
#>   columns      2 rows
#>   style        1 row
#>   cell_styles   0 rows
#>   col_header   4 rows
#>   report       0 rows
#>   page         0 rows
#>   header       0 rows
#>   footer       0 rows
#>   titles       0 rows
#>   footnotes    0 rows
#>   tokens       0 rows
```
