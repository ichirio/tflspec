# What the ARS does not say

What the ARS does not say

## Usage

``` r
tfl_ars_unmapped(ars)
```

## Arguments

- ars:

  A
  [`tfl_ars()`](https://ichirio.github.io/tflspec/reference/tfl_ars.md).

## Value

A data frame: `where` (the output / analysis or sheet), `item` (the spec
column) and `reason`.

## Examples

``` r
# a condition with a function call has no ARS form, so it is listed
sp <- tfl_ard_spec(list(
  study = data.frame(key = "id", value = "USUBJID"),
  datasets = data.frame(dataset = "ADSL", path = "adam/ADSL.rds"),
  populations = data.frame(population_id = "SAF", dataset = "ADSL",
                           where = "!is.na(SAFFL)"),
  analyses = data.frame(output_id = "T1", analysis_id = "AGE",
                        method = "continuous", population_id = "SAF",
                        by = "TRT01A", variables = "AGE")))
tfl_ars_unmapped(tfl_ars(sp, purpose = "PRIMARY OUTCOME MEASURE"))
#>   where              item
#> 1   SAF populations$where
#>                                                                                               reason
#> 1 `!is.na(SAFFL)` has no ARS WhereClause (a comparison of one variable with values, joined by & | !)
```
