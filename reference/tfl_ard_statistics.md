# The statistics an ARD analysis may ask for

Each statistic's `kind` – which methods give it: `continuous`,
`categorical`, `missing`, or `result` (what a confidence interval, a
test or a model gives) –, its label, the format its `stat_fmt` gets
unless the method or the analysis gives another, and, for the continuous
statistics cards does not compute itself (CV, geometric mean,
percentiles ...), the R function written into the ARD program.

## Usage

``` r
tfl_ard_statistics(kind = NULL)
```

## Arguments

- kind:

  Only the statistics of these kinds; `NULL` for all.

## Value

A data frame: `statistic`, `kind`, `group`, `label`, `fmt`, `fun`,
`note`, `min_n` (the values the statistic needs: fewer non-missing
values give missing, never an error or NaN; blank: no limit).

## Details

An analysis's `formats` are `statistic=format` pairs, `|` between them
(`mean=xx.xx | sd=xx.xxx`); `VARIABLE:statistic=format` for one variable
only. A format is `xx.x` (as many x after the point as decimals),
`xx.x%` (a proportion as a percent), `xx.x*1000` (the value times 1000,
with that many decimals: a rate per 1,000 person-years written from a
rate per person-year), a number of decimals, or `pvalue` (`<0.001`, else
3 decimals).

The catalog is the core series' (`ard_statistics.yml` of the series
`tflspec_v1`,
[`tfl_series_dir()`](https://ichirio.github.io/tflspec/reference/tfl_series_dir.md):
tflspec has no catalog of its own) unless a function that uses it is
given `statistics =`: a data frame, or the path of its part file
([`tfl_read_ard_statistics()`](https://ichirio.github.io/tflspec/reference/tfl_read_ard_methods.md)).
A study reads its own copy of the series' file.

## Examples

``` r
head(tfl_ard_statistics("continuous"))
#>   statistic       kind group                        label   fmt  fun
#> 1         N continuous cards Number of non-missing values    xx <NA>
#> 2      mean continuous cards                         Mean  xx.x <NA>
#> 3        sd continuous cards                           SD xx.xx <NA>
#> 4    median continuous cards                       Median  xx.x <NA>
#> 5       p25 continuous cards         Q1 (25th percentile)  xx.x <NA>
#> 6       p75 continuous cards         Q3 (75th percentile)  xx.x <NA>
#>                                              note min_n
#> 1 the missing are counted by the method `missing`  <NA>
#> 2                                            <NA>  <NA>
#> 3                                            <NA>  <NA>
#> 4                                            <NA>  <NA>
#> 5                                            <NA>  <NA>
#> 6                                            <NA>  <NA>
```
