# BIGN: the column headings' N, apart from the table's rows

A report's ARD holds the subjects of each group as the rows of its
`BIGN` analysis (`analysis_id == "BIGN"`): they are the column headings'
N, not the table's cells. tflspec takes them out before the table is
made and gives their numbers to rtfreporter apart, as
`plan_col_header(values = )`; rtfreporter reads no `analysis_id`.
[`tfl_content_run()`](https://ichirio.github.io/tflspec/reference/tfl_content_run.md)
calls these two. They are the study helpers `bign_values()` and
`bign_drop()`
([`tfl_helpers_code()`](https://ichirio.github.io/tflspec/reference/tfl_helpers_code.md)):
the program of a table made from an ARD calls those, so it runs without
tflspec, and the rule is written once.

## Usage

``` r
tfl_bign_values(ard, labels = NULL, total = NULL, page = NULL)

tfl_bign_drop(ard)
```

## Arguments

- ard:

  An ARD (a data frame with `analysis_id`, `stat_name` and `stat`).
  Without those columns, or with no BIGN row, nothing is found and
  nothing changes.

- labels:

  The labels the table's column variable takes (a named character
  vector, code = label, as its `plan_labels()` entry): the numbers are
  named as the columns are. `NULL`: the codes.

- total:

  The Total column's heading, when the table has one (`plan_total()`'s
  label, "Total" when it gives none): its N is the groups' sum, under
  that name. `NULL` (default): no Total column.

- page:

  The name of the variable the table's pages are of (a table with a page
  for each value of a subject variable), when BIGN counts by it too. The
  numbers are then each page's own: `n` is a function of the page's
  data. `NULL` (default): one table.

## Value

`tfl_bign_values()`: `list(n = )`, the n of each group named by its
value (one unnamed number when BIGN has no group), for
`plan_col_header(values = )`; `NULL` when the ARD has no BIGN row.
`tfl_bign_drop()`: the ARD without its BIGN rows, nor the rows of the
subjects with a record (`ANY_RECORD`, kept as its attribute
`tfl_any_record`), which no table prints.

## Examples

``` r
ard <- data.frame(analysis_id = c("BIGN", "BIGN", "SEX"),
                  variable_level = I(list("Drug X", "Control", "F")),
                  stat_name = c("n", "n", "n"), stat = I(list(80, 78, 41)))
tfl_bign_values(ard, labels = c("Drug X" = "Drug X 200 mg"))
#> $n
#> Drug X 200 mg       Control 
#>            80            78 
#> 
tfl_bign_values(ard, total = "Total")
#> $n
#>  Drug X Control   Total 
#>      80      78     158 
#> 
nrow(tfl_bign_drop(ard))
#> [1] 1
```
