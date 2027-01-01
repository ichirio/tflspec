# Write a CDISC ARS reporting event as JSON

The JSON of the CDISC Analysis Results Standard v1.0 model, the form ARS
is exchanged in (and what siera's `readARS()` and CDISC's own tools
read). The same specs always give the same file.

## Usage

``` r
tfl_write_ars_json(ars, path, pretty = TRUE)
```

## Arguments

- ars:

  A
  [`tfl_ars()`](https://ichirio.github.io/tflspec/reference/tfl_ars.md).

- path:

  Destination `.json`.

- pretty:

  Indent the JSON.

## Value

`path`, invisibly.

## See also

[`tfl_check_ars()`](https://ichirio.github.io/tflspec/reference/tfl_check_ars.md)

## Examples

``` r
sp <- tfl_ard_spec(list(
  study = data.frame(key = "id", value = "USUBJID"),
  datasets = data.frame(dataset = "ADSL", path = "adam/ADSL.rds"),
  populations = data.frame(population_id = "SAF", dataset = "ADSL",
                           where = "SAFFL == \"Y\""),
  analyses = data.frame(output_id = "T1", analysis_id = "AGE",
                        method = "continuous", population_id = "SAF",
                        by = "TRT01A", variables = "AGE")))
f <- tempfile(fileext = ".json")
ars <- tfl_ars(sp, study_id = "XMP-1", purpose = "PRIMARY OUTCOME MEASURE")
tfl_write_ars_json(ars, f)
file.exists(f)
#> [1] TRUE
unlink(f)
```
