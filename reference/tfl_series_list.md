# The series found

`tfl_series_list()` lists the series in the source folders
[`tfl_series_dir()`](https://ichirio.github.io/tflspec/reference/tfl_series_dir.md)
looks in (the first folder that has a series's name wins). A study does
not read these folders: it reads its own copy of a series
(`tflplanner::tfl_copy_templates()`).

## Usage

``` r
tfl_series_list(dir = NULL)
```

## Arguments

- dir:

  A folder (or folders) of series, looked in first.

## Value

A data frame – `name`, `label`, `released`, `path`, `source` (`"dir"`,
`"option"`, `"company"` – a company package's, the option
`tflspec.series_packages` – or `"package"`, tflspec's own).

## See also

[`tfl_series_dir()`](https://ichirio.github.io/tflspec/reference/tfl_series_dir.md),
`tflplanner::tfl_copy_templates()`

## Examples

``` r
tfl_series_list()[, c("name", "label", "source")]
#>         name             label  source
#> 1 tflspec_v1 tflspec templates package
```
