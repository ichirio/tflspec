# A table's plan from its definition

Builds the
[`rtfreporter::table_plan()`](https://ichirio.github.io/rtfreporter/reference/table_plan.html)
a table definition stands for: the roles of its `tables` sheet go into
`table_plan()`, and the other sheets become the plan's first layers
through the same verbs
[`tfl_table_code()`](https://ichirio.github.io/tflspec/reference/tfl_table_code.md)
writes — so a verb written afterwards still wins, which is how one
report departs from the study's workbook in a line of code. The data
comes first, so it pipes.

## Usage

``` r
tfl_table_plan(data, spec, output_id = NULL, ...)
```

## Arguments

- data:

  The normalized ARD, as
  [`rtfreporter::table_plan()`](https://ichirio.github.io/rtfreporter/reference/table_plan.html)
  takes it.

- spec:

  A table definition
  ([`tfl_read_table_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_table_spec.md),
  [`tfl_table_spec()`](https://ichirio.github.io/tflspec/reference/tfl_table_spec.md)).

- output_id:

  The table, when the definition has several.

- ...:

  Roles for
  [`rtfreporter::table_plan()`](https://ichirio.github.io/rtfreporter/reference/table_plan.html)
  (`cols`, `rows`, `label`, `stat`); one given here wins over the
  workbook's. Everything else is a layer: add its verb after this call.

## Value

An
[`rtfreporter::table_plan()`](https://ichirio.github.io/rtfreporter/reference/table_plan.html).

## See also

[`tfl_table_code()`](https://ichirio.github.io/tflspec/reference/tfl_table_code.md),
the same steps as code.

## Examples

``` r
if (requireNamespace("cards", quietly = TRUE) &&
    requireNamespace("rtfreporter", quietly = TRUE)) {
  spec <- tfl_read_table_spec(system.file("extdata", "ard-spec", "DM.xlsx",
                                          package = "tflspec"))
  ard <- cards::ard_stack(adsl[adsl$SAFFL == "Y", ], .by = TRT01A,
                          cards::ard_continuous(variables = AGE),
                          cards::ard_categorical(variables = c(AGEGR1, SEX)))
  plan <- suppressMessages(tfl_table_plan(rtfreporter::normalize_ard(ard), spec))
  # this report's own change, under what the spec says
  plan <- rtfreporter::plan_paginate_rows(plan, max_rows = 40)
  head(suppressMessages(rtfreporter::plan_apply(plan, "table")))
}
#>              group     label      Drug X     Control
#> 1      Age (years)         n          80          78
#> 2      Age (years) Mean (SD) 60.1 (9.59) 62.7 (9.76)
#> 3      Age (years)    Median        59.5        62.5
#> 4      Age (years)  Min, Max      39, 82      42, 85
#> 5 Age group, n (%)       <65   57 (71.3)   44 (56.4)
#> 6 Age group, n (%)      >=65   23 (28.8)   34 (43.6)
```
