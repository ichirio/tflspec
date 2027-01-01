# The code that reads one dataset of a data catalog

Writes `adsl <- haven::read_xpt("data/adam/adsl.xpt")` (the reader
follows the file's extension: `.rds`, `.xpt`, `.sas7bdat`, `.csv`,
`.parquet`, and `.rda` / `.RData` holding one dataset) into an object
named after the dataset, its derived columns, and
`adsl <- blank_as_na(adsl)` (a blank text value is `NA`, as in the
study's `study$adam`; `blank_as_na()` is a study helper,
[`tfl_helpers_code()`](https://ichirio.github.io/tflspec/reference/tfl_helpers_code.md));
with `adam_meta`, then the levels of the code lists it maps to the
dataset's variables, as `study$adam` has them:
`adsl <- set_levels(adsl, SEX = adam_codes("CL.SEX"))` (the program
writes `study$adam_meta` before it,
[`tfl_listing_code()`](https://ichirio.github.io/tflspec/reference/tfl_listing_code.md)).

## Usage

``` r
tfl_read_data_code(datasets, dataset, adam_meta = NULL)
```

## Arguments

- datasets:

  The data catalog: a data frame with `dataset`, `path` and `derive`
  (`NAME = R expression`, `|` between them), as the `datasets` sheet of
  an
  [`tfl_ard_spec()`](https://ichirio.github.io/tflspec/reference/tfl_ard_spec.md).

- dataset:

  The dataset to read.

- adam_meta:

  The study's ADaM metadata whose levels the read puts on (an ARD
  definition's `adam_meta`, which a YAML study's carries under
  `settings: adam_levels: define_xml` or `define_spec`); `NULL`
  (default): none.

## Value

The code, one element per line. A dataset the catalog does not have
gives a [`stop()`](https://rdrr.io/r/base/stop.html) line, so the
program says so when it runs.

## Examples

``` r
catalog <- data.frame(dataset = "ADSL", path = "data/adam/adsl.xpt",
                      derive = "AGE65 = ifelse(AGE >= 65, 'Y', 'N')")
writeLines(tfl_read_data_code(catalog, "ADSL"))
#> adsl <- haven::read_xpt("data/adam/adsl.xpt")
#> adsl <- transform(adsl, AGE65 = ifelse(AGE >= 65, 'Y', 'N'))
#> adsl <- blank_as_na(adsl)
# a dataset that is not in the catalog
tfl_read_data_code(catalog, "ADAE")
#> [1] "stop(\"tflspec: dataset ADAE is not in the data catalog.\")"
```
