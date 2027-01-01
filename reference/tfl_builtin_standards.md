# The core series' company inputs

The company's inputs the study's programs read when they are given none:
`about` (the standards' name, version, owner and date, which a new
study's `company_setup.R` names), `setup_code` (the lines of R a new
study's `company_setup.R` starts with, one a row, each with a note: the
packages every program uses, `options(warn = 1)` and the days in a week,
a month and a year,
[`tfl_time_unit_days()`](https://ichirio.github.io/tflspec/reference/tfl_time_unit_days.md))
and `code_templates` (the code a report program writes where the report
says none: `table_data` takes a table's rows of the study ARD,
`table_process` normalizes them, `figure_plot` is a figure's plot before
it is written, `setup` the code every report of a new study runs first,
blank here). The figure style's are
[`tfl_fig_style()`](https://ichirio.github.io/tflspec/reference/tfl_fig_style.md),
the ARD catalogs'
[`tfl_ard_statistics()`](https://ichirio.github.io/tflspec/reference/tfl_ard_statistics.md)
and
[`tfl_ard_methods()`](https://ichirio.github.io/tflspec/reference/tfl_ard_methods.md).

## Usage

``` r
tfl_builtin_standards()
```

## Value

A list of three data frames: `about` (`key`, `value`), `setup_code`
(`code`, `note`) and `code_templates` (`name`, `code`, `note`).

## Details

`setup_code` and `code_templates` are part SPEC files of the series, not
tflspec's: `setup_code.yml`
([`tfl_read_setup_code()`](https://ichirio.github.io/tflspec/reference/tfl_read_code_templates.md))
and `code_templates.yml`
([`tfl_read_code_templates()`](https://ichirio.github.io/tflspec/reference/tfl_read_code_templates.md))
of the core series `tflspec_v1`, read through its folder
([`tfl_series_dir()`](https://ichirio.github.io/tflspec/reference/tfl_series_dir.md));
beside them are its `ard_statistics.yml` and `ard_methods.yml`
([`tfl_read_ard_methods()`](https://ichirio.github.io/tflspec/reference/tfl_read_ard_methods.md))
and `options.yml`. A study reads its own copy of the series' files; a
file the series has not is an error.

## See also

[`tfl_setup_program()`](https://ichirio.github.io/tflspec/reference/tfl_setup_program.md),
[`tfl_report_program()`](https://ichirio.github.io/tflspec/reference/tfl_report_program.md)

## Examples

``` r
tfl_builtin_standards()$setup_code$code
#> [1] "library(cards)"            "library(dplyr)"           
#> [3] "library(rtfreporter)"      "options(warn = 1)"        
#> [5] "days_per_week <- 7"        "days_per_month <- 30.4375"
#> [7] "days_per_year <- 365.25"  
```
