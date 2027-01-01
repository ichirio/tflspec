# A study standard's value

A study standard's value, as a template's reference to it reads it (a
parameter's `study:`): the one reader of the study standard.

## Usage

``` r
tfl_study_value(study, key, output = NULL)
```

## Arguments

- study:

  The study
  ([`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md)).

- key:

  A study-standard key (`<verb>.<argument>[.<name>]`, `settings.<name>`,
  `figure_style.<...>`); several are read in order.

- output:

  The report: the cards of its style's chain are read; `NULL`:
  `style_table` of the study's one series.

## Value

A list: `value` (`NULL` when the study has none), `key` (the key read,
`NA` none) and `from` (the layer it came from: `"defaults"` for the
series' look cards (its kind's), `"style:<name>"` for another definition
on the chain, `"settings"`, `"figure_style"`; `NA` none).

## Examples

``` r
s <- tfl_read_study_spec(system.file("extdata", "spec-yaml", package = "tflspec"))
tfl_study_value(s, "plan_cells.categorical")$from
#> [1] "defaults"
```
