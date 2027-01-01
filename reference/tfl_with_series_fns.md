# Evaluate code with a report's series functions in scope

A series may bring R functions of its own (its `R/` folder, or the
installed package its `series.yml` names), each with a definition in its
roxygen `@section tflspec:`. They are in the function dictionary only
for the reports of a template of that series:
[`tfl_schema()`](https://ichirio.github.io/tflspec/reference/tfl_schema.md),
[`tfl_arg_defs()`](https://ichirio.github.io/tflspec/reference/tfl_arg_defs.md),
[`tfl_schema_check()`](https://ichirio.github.io/tflspec/reference/tfl_schema_check.md)
and the code writers see them inside this scope. A tool that shows or
checks a report's cards (an app's card editor) evaluates its calls in
it.

## Usage

``` r
tfl_with_series_fns(output, code, study = NULL)
```

## Arguments

- output:

  A report
  ([`tfl_output()`](https://ichirio.github.io/tflspec/reference/tfl_r.md),
  or as
  [`tfl_resolve_output()`](https://ichirio.github.io/tflspec/reference/tfl_resolve_output.md)
  gives it, which keeps the functions it was resolved with). Its
  template's series (`template: name: <series>/<name>`) gives the
  functions; a report with no template, or of a series with none, has
  none.

- code:

  The code to evaluate, as it is written (evaluated lazily, once, in the
  caller's frame).

- study:

  The study (as
  [`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md)
  gives it, or its folder): its copy of the series is read. `NULL`: the
  series' search folders
  ([`tfl_series_dir()`](https://ichirio.github.io/tflspec/reference/tfl_series_dir.md)).

## Value

The value of `code`.

## See also

[`tfl_series_read()`](https://ichirio.github.io/tflspec/reference/tfl_series_dir.md),
[`tfl_schema()`](https://ichirio.github.io/tflspec/reference/tfl_schema.md)

## Examples

``` r
# a fictional series with one function in its R/ folder
d <- tempfile("series")
dir.create(file.path(d, "demo_v1", "R"), recursive = TRUE)
writeLines(c("name: demo_v1", "package: demoseries"),
           file.path(d, "demo_v1", "series.yml"))
writeLines(c(
  "#' Curves of a fictional series",
  "#' @param data The rows drawn.",
  "#' @param strata The grouping variable.",
  "#' @param linewidth The curves' line width.",
  "#' @section tflspec:",
  "#' ```yaml",
  "#' description: \"Curves of the rows by a group.\"",
  "#' figure: plot",
  "#' stage: mapping",
  "#' args:",
  "#'   strata: {type: column}",
  "#' ```",
  "demo_curves <- function(data, strata, linewidth = 0.5) NULL"),
  file.path(d, "demo_v1", "R", "demo_curves.R"))
old <- options(tflspec.series_dir = d)
o <- tfl_output("F-1", "figure", template = list(name = "demo_v1/demo_fig"))
tfl_schema("demo_curves")                       # NULL: out of scope
#> NULL
tfl_with_series_fns(o, tfl_schema("demo_curves")$package)
#> [1] "demoseries"
tfl_with_series_fns(o, tfl_arg_defs(fn = "demo_curves"))[, c("name", "type")]
#>        name   type
#> 1    strata column
#> 2 linewidth number
options(old)
```
