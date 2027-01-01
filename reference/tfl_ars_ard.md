# Make the ARD of a CDISC ARS reporting event with siera

Has siera (pharmaverse) make the ARD the reporting event describes:
writes the ADaM it reads as CSV files (siera's programmes read
`<DATASET>.csv`), the event as ARS JSON, has
[`siera::readARS()`](https://clymbclinical.github.io/siera/reference/readARS.html)
write one programme per output, and runs them. With
[`tfl_build_ard()`](https://ichirio.github.io/tflspec/reference/tfl_build_ard.md)
on the same spec this is a round trip: the ARS says the same analyses as
the spec when the two ARDs hold the same numbers.

## Usage

``` r
tfl_ars_ard(ars, adam, dir = tempfile("tfl_ars_"), keep = FALSE)
```

## Arguments

- ars:

  A
  [`tfl_ars()`](https://ichirio.github.io/tflspec/reference/tfl_ars.md)
  written with `profile = "siera"`.

- adam:

  The ADaM: a named list of data frames, or a folder
  ([`tfl_read_adam()`](https://ichirio.github.io/tflspec/reference/tfl_read_adam.md)).

- dir:

  A folder for the CSV files, the JSON and siera's programmes: a new
  one, or one with nothing in it. A folder with files in it is an error.

- keep:

  `TRUE` keeps what was written. By default it is removed at the end; a
  folder that was there before stays.

## Value

The ARD (one data frame, all outputs), with siera's `OutputId` and
`AnalysisId` given back as the spec's `output_id` and the ARS analysis
id. With `keep = TRUE`, attribute `dir`.

## Details

CSV keeps text and numbers; a date becomes text and a code with leading
zeros may become a number. A variable of the event that is a date, or
text of digits with a leading zero, is warned about before it is
written.

## See also

[`tfl_ars()`](https://ichirio.github.io/tflspec/reference/tfl_ars.md),
[`tfl_build_ard()`](https://ichirio.github.io/tflspec/reference/tfl_build_ard.md)

## Examples

``` r
# \donttest{
# siera's programmes read the data with readr
if (requireNamespace("siera", quietly = TRUE) &&
    requireNamespace("readr", quietly = TRUE) &&
    requireNamespace("cards", quietly = TRUE)) {
  sp <- tfl_ard_spec(list(
    study = data.frame(key = "id", value = "USUBJID"),
    datasets = data.frame(dataset = c("ADSL", "ADAE"),
                          path = c("adam/ADSL.rds", "adam/ADAE.rds")),
    populations = data.frame(population_id = "SAF", dataset = "ADSL",
                             where = "SAFFL == \"Y\""),
    analyses = data.frame(output_id = "T1", analysis_id = "TEAE",
                          method = "hierarchical", dataset = "ADAE",
                          population_id = "SAF", where = "TRTEMFL == \"Y\"",
                          by = "TRTA", variables = "AEBODSYS | AEDECOD",
                          args = "over_variables = TRUE")))
  ard <- tfl_ars_ard(tfl_ars(sp, profile = "siera",
                             purpose = "PRIMARY OUTCOME MEASURE"),
                     list(ADSL = as.data.frame(cards::ADSL),
                          ADAE = as.data.frame(cards::ADAE)))
  head(ard[, c("OutputId", "variable", "stat_name", "stat")])
}
#> # An ARD data frame: 6 × 4
#>   OutputId variable stat_name   stat
#>   <chr>    <chr>    <chr>     <list>
#> 1 T1       TRTA     n         86    
#> 2 T1       TRTA     n         84    
#> 3 T1       TRTA     n         84    
#> 4 T1       .flag_   n         65    
#> 5 T1       .flag_   p          0.756
#> 6 T1       .flag_   n         76    
# }
```
