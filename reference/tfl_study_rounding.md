# The study's rounding, on every report

The one public reader and writer of the study's rounding:
`spec/options.yml` `rounding:`, which every report and ARD program of
the study uses (`options(rtfreporter.rounding = , cards.round_type = )`
in their setup), whatever a layer, a template or the report itself says.
A study with no `rounding:` uses `r`; `rounding: sas` is the choice for
numbers that are compared with SAS output.
[`tfl_write_study_part()`](https://ichirio.github.io/tflspec/reference/tfl_write_study_part.md)
writes it (`part = "options"`), in its one form:

## Usage

``` r
tfl_study_rounding(study, value)
```

## Arguments

- study:

  A study read with
  [`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md).

- value:

  `"sas"` (half away from zero) or `"r"` (half to even) to set the
  rounding; `NULL` (or `NA`, `""`) to say none. Missing: the study's
  rounding is returned.

## Value

With `value` missing: `"sas"` or `"r"` (`"r"` when the study says none:
it is what the programs use then). Else the study, its
`options$rounding` set (write it with
[`tfl_write_study_part()`](https://ichirio.github.io/tflspec/reference/tfl_write_study_part.md)).

## Details

    rounding: sas

## Examples

``` r
d <- system.file("extdata", "spec-yaml", package = "tflspec")
s <- tfl_read_study_spec(d)
tfl_study_rounding(s)
#> [1] "r"
s <- tfl_study_rounding(s, "r")
tfl_study_rounding(s)
#> [1] "r"
```
