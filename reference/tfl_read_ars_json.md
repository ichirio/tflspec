# Read a CDISC ARS reporting event from JSON

Reads an ARS v1.0 JSON file – written by
[`tfl_write_ars_json()`](https://ichirio.github.io/tflspec/reference/tfl_write_ars_json.md)
or by any other tool – as the model
[`tfl_ars()`](https://ichirio.github.io/tflspec/reference/tfl_ars.md)
makes. A reference that names nothing (a method, an analysis set, a
grouping ...) stops it; a missing purpose or reason is warned about.
[`tfl_ars_to_specs()`](https://ichirio.github.io/tflspec/reference/tfl_ars_to_specs.md)
turns it into specs.

## Usage

``` r
tfl_read_ars_json(path)
```

## Arguments

- path:

  An ARS `.json` file.

## Value

A `tfl_ars`. Its profile is `"siera"` when its methods carry siera code
templates, else `"cdisc"`.

## See also

[`tfl_ars_to_specs()`](https://ichirio.github.io/tflspec/reference/tfl_ars_to_specs.md),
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
ars <- tfl_read_ars_json(f)
class(ars)
#> [1] "tfl_ars"
unlink(f)
```
