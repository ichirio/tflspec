# The style definitions of a study's series

The styles a report may name in `template:` (`<series>/<name>`): the
style definitions of the study's copied series
(`spec/series/<series>/templates/<name>.yml`, else the installed
series'), such as `tflspec_v1`'s page styles `page_standard`,
`page_small` and its looks `style_table`, `style_figure`. A style is a
definition of a style's keys only (`name`, `label`, `extends`, `page`,
`content`, `figure_style`). A study's extra style is a definition file
added to its copy.

## Usage

``` r
tfl_styles(study, series = NULL)
```

## Arguments

- study:

  The study: a `tfl_study_spec`
  ([`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md))
  or the path of the study's folder.

- series:

  The series; `NULL` (default): the study's one copied series (a study
  with none, or several, stops).

## Value

A data frame, one row a style: `name`; `series`; `extends` (the
definition it extends, several comma joined, `NA` for none); `page_keys`
(the keys of its folded page, comma joined, empty for none).

## Examples

``` r
s <- tfl_read_study_spec(system.file("extdata", "spec-yaml", package = "tflspec"))
tfl_styles(s)
#>            name     series extends
#> 1    page_small tflspec_v1    <NA>
#> 2 page_standard tflspec_v1    <NA>
#> 3  style_figure tflspec_v1    <NA>
#> 4   style_table tflspec_v1    <NA>
#>                                         page_keys
#> 1 rtf_page, rtf_style, rtf_tables, header, footer
#> 2 rtf_page, rtf_style, rtf_tables, header, footer
#> 3                                                
#> 4                                                
```
