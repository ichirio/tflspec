# Write all of a template's arguments in a report SPEC, or only those it sets

Returns the report with its `template:` written in full (every argument
of the template, each with its value) or minimal (the required
arguments, the source datasets, and what the report changes). Both forms
make the same output, and a report is read in either form. Use it for a
new report, and to convert one from one form to the other; reading and
writing a report never convert it.

## Usage

``` r
tfl_report_params(
  output,
  study = NULL,
  params = c("full", "minimal"),
  sample = FALSE
)
```

## Arguments

- output:

  A `tfl_output` as read or made
  ([`tfl_read_output()`](https://ichirio.github.io/tflspec/reference/tfl_read_output.md),
  [`tfl_output()`](https://ichirio.github.io/tflspec/reference/tfl_r.md)),
  not resolved.

- study:

  The study spec
  ([`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md)),
  or a study folder; `NULL` for none (the template of the package's
  series).

- params:

  `"full"` (default) or `"minimal"`.

- sample:

  For a new report made in full: `TRUE` writes the template's sample
  values (`sample:`, typical values to edit for the study) for the
  arguments that have no other value. Of arguments of which one is
  enough (`continuous`, `categorical`), none gets its sample when the
  report gives one of them. `FALSE` (default) for a conversion: the
  output stays the same.

## Value

The report, a `tfl_output`.

## Details

In full, an argument's value is the report's, else the template's
default (a `!series` or `!study` default as the value it has now), else
`~` (no value). The values are the report's from then on: a later change
of the template's, the series' or the study's default does not reach
them. Arguments that cannot be given together are written so that the
report is valid: one that takes the place of others (`instead_of:`, a
`col_header` that replaces `heading`) is written only when the report
gives it, and the others then not; one that needs another (`only_with:`,
`by_heading` with `by`) only when that one has a value. A `!fixed`
argument is not written.

In minimal, a value equal to the template's default is taken out, but
for the source datasets (`from`, `subject_from`). A required argument
with no value is written `~`, for the user to fill in.

Only a report of a series' template is changed; another is returned as
it is.

## See also

[`tfl_output()`](https://ichirio.github.io/tflspec/reference/tfl_r.md),
[`tfl_arg_defs()`](https://ichirio.github.io/tflspec/reference/tfl_arg_defs.md),
[`tfl_write_output()`](https://ichirio.github.io/tflspec/reference/tfl_read_output.md)

## Examples

``` r
o <- tfl_output("T-1", "table", template = list(
  name = "tflspec_v1/t_summary", population = "SAF", by = "TRT01A", continuous = "AGE"))
names(o$template$args)
#> [1] "from"       "population" "by"         "continuous"
full <- tfl_report_params(o)
names(full$template$args)
#>  [1] "from"              "population"        "where"            
#>  [4] "by"                "page_by"           "page_heading"     
#>  [7] "continuous"        "categorical"       "total"            
#> [10] "total_label"       "missing_row"       "missing_label"    
#> [13] "col_header_n_data" "denominator"       "analysis_ids"     
#> [16] "statistics"        "formats"           "labels"           
#> [19] "value_labels"      "nest"              "cells"            
#> [22] "count_cell"        "col_header"        "col_header_values"
#> [25] "max_rows"          "cont_label"        "min_group_rows"   
#> [28] "empty_text"       
names(tfl_report_params(full, params = "minimal")$template$args)
#> [1] "from"       "population" "by"         "continuous"
```
