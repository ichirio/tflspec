# Write one part of a study's YAML spec

Writes the study-level file of one part of a
[`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md)
result – what a builder changes for the whole study (the rounding every
report uses, `study$options`) – in the form the reader reads.
`"defaults"` stops: `spec/defaults.yml` holds the whole study's code
lists, ADaM metadata and figure style, which no builder writes here, and
the study's page and content defaults are its copy of the series
(`spec/series/<series>/templates/standard*.yml`).

## Usage

``` r
tfl_write_study_part(study, part, path = NULL, name = NULL)
```

## Arguments

- study:

  A `tfl_study_spec`.

- part:

  `"data"`, `"toc"` or `"options"` (`spec/options.yml`: the rounding and
  the company's tokens). (`"defaults"` and `"patterns"` stop.)

- path:

  The file; `NULL`: the study's own (`spec/defaults.yml` ...).

- name:

  Removed with `part = "patterns"`; a value stops.

## Value

`path`, invisibly.

## Examples

``` r
d <- system.file("extdata", "spec-yaml", package = "tflspec")
s <- tfl_read_study_spec(d)
f <- tempfile(fileext = ".yml")
tfl_write_study_part(s, "toc", f)
```
