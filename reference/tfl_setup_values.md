# What a study's setup files say: their packages and time units

The setup files a program runs first (a study's company setup, its
generated setup and the user's own, in that order) attach the packages
the programs use and may set the days in a week, a month and a year.
This reads both from the files' text, without running it.

## Usage

``` r
tfl_setup_values(files)
```

## Arguments

- files:

  The files' text, in the order a program runs them: a list, an element
  a file (its lines, or one string); `NULL` for a file that is not
  there. One character vector is one file.

## Value

A list. `attached`: the packages the files attach with
[`library()`](https://rdrr.io/r/base/library.html) or
[`require()`](https://rdrr.io/r/base/library.html) (wherever the call
is: inside
[`suppressPackageStartupMessages()`](https://rdrr.io/r/base/message.html)
too), in the order they run, each once; none when the files' code does
not parse. Those of the ARD section of `study_setup.R`
([`tfl_setup_program()`](https://ichirio.github.io/tflspec/reference/tfl_setup_program.md))
are not counted: they attach what the rest does not. `time_units`:
[`tfl_time_unit_days()`](https://ichirio.github.io/tflspec/reference/tfl_time_unit_days.md),
with the values the files set on a line of their own
(`days_per_month <- 30`), the last one winning as when they run.

## Examples

``` r
tfl_setup_values(list(
  c("library(cards)", "suppressPackageStartupMessages(library(dplyr))"),
  NULL,
  c("days_per_month <- 30  # our convention", "library(cards)")))
#> $attached
#> [1] "cards" "dplyr"
#> 
#> $time_units
#>  days_per_week days_per_month  days_per_year 
#>           7.00          30.00         365.25 
#> 
```
