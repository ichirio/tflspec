# A template report written out as its items

The B use of a report's template SPEC (`template: {name, args}` in its
YAML file): the report as a report SPEC that prints the same as the
template report (A = B). Its `template:` names the style the template
report folds on – the style in its template's chain
(`<series>/page_standard+style_table`, `<series>/page_small` ...). The
report then writes, as its own blocks in positive form, everything where
the template report's fold differs from that style's fold: each card the
style's fold has not, or has with other arguments (with its `id:`; a
creator card, the arguments that differ, an argument the style's has and
the template report's has not as `!unset`), a style's card of an `id:`
the template report has not as `- <fn>: !unset`; each page key and band
line that differs, one the style sets and the template report has not as
`!unset`; its data and analysis rows. Each item the template made keeps
the mark `from = "template:<name>"`. The report is then a report SPEC of
its own cards: later changes of the template do not reach it. The style
is read in the study's copy of the series
(`tflplanner::tfl_copy_templates()`).

## Usage

``` r
tfl_template_to_spec(output, study)
```

## Arguments

- output:

  A `tfl_output` as read from its file
  ([`tfl_read_output()`](https://ichirio.github.io/tflspec/reference/tfl_read_output.md)).

- study:

  Its study
  ([`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md)).

## Value

The `tfl_output`, unresolved: write it with
[`tfl_write_output()`](https://ichirio.github.io/tflspec/reference/tfl_read_output.md).
A report with no template SPEC comes back as it is.

## Examples

``` r
d <- system.file("extdata", "spec-yaml", package = "tflspec")
s <- tfl_read_study_spec(d)
o <- tfl_output("T-9", "table",
                template = list(name = "tflspec_v1/t_summary", population = "SAF",
                                by = "TRT01A", continuous = "AGE"))
b <- tfl_template_to_spec(o, s)
b$template$name
#> [1] "tflspec_v1/page_standard+style_table"
vapply(b$content, function(it) it$fn, "")
#> [1] "table_plan"         "plan_cells"         "plan_col_header"   
#> [4] "plan_empty"         "plan_paginate_rows"
```
