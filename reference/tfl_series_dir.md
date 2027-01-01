# Series of templates

A series is a versioned folder of template SPECs (`tflspec_v1`,
`acme_v1`, ...): `series.yml` (`name`, `label`, `released`, `needs`,
`fixes`, the values its templates read with `!series K` under `values:`,
and, optionally, what each value means under `descriptions:` (a value's
key and one line of English, for a screen that shows the values) – and
`templates/<name>.yml`. A report SPEC names a template as
`template: name: tflspec_v1/t_summary`.

## Usage

``` r
tfl_series_dir(series, dir = NULL)

tfl_series_read(series, dir = NULL)
```

## Arguments

- series:

  The series's name: lower-case letters, digits and `_`, starting with a
  letter.

- dir:

  A folder (or folders) of series, looked in first; `NULL` for the
  default search only.

## Value

`tfl_series_dir()`: the folder of the series (stops if none has it).
`tfl_series_read()`: a list of class `tfl_series` – `name`, `label`,
`released`, `needs`, `fixes`, `values` (a named list), `descriptions` (a
named character vector, a value's key to its meaning; empty if the
series has none), `package` (its R package's name, or `NULL`),
`functions` (its R functions' dictionary entries, by
`package::function`; empty if it has none), `r_dir` (the `R/` folder
they were read from, or `NA`: none, or the installed package's),
`styles` (its page sets by name, each the set's page; empty if it has
none), `path` (the series's folder) and `file` (its `series.yml`).

## Details

These folders are the sources (the company's and tflspec's own). A study
does not read them: it copies the `series.yml` and the templates its
reports use into `<study>/spec/series/<series>/`
(`tflplanner::tfl_copy_templates()`) and reads its copy, and it changes
a value in its copy's `values:` (`tflplanner::tfl_series_values_set()`).

A template's default may read the study first
(`!study {key: ..., fallback: !series ...}`). A series's `values:` hold
no `!study` (the series is the study's fallback). A template's styles
are definitions of the series it extends, a page style and a look
(`extends: [page_standard, style_table]`; in `tflspec_v1` the page
styles `page_standard`, `page_small` and the looks `style_table`,
`style_figure`).

`tfl_series_dir()` finds the source folder of a series. It looks in
`dir`, then `getOption("tflspec.series_dir")` (tflplanner sets it to its
home's `standards/series`), then the `series/` folder of each company
package that `getOption("tflspec.series_packages")` names (a company
package adds its name in its `.onLoad()`), then the series that come
with tflspec (`system.file("series", package = "tflspec")`); the first
folder that holds `<series>/series.yml` wins. tflspec reads no home
folder of its own. `tfl_series_read()` reads its `series.yml`.

A series folder is an R package's source: its own R functions, which its
templates' cards call, are in `R/` beside `series.yml` (`../R` when
`series.yml` is in a package's `inst/`; a study's copy keeps `R/` in
`spec/series/<series>/R/`), one function a file, the file named after
it. A function is defined in its roxygen comments: a `@section tflspec:`
holding a ```` ```yaml ```` block, an entry of the function dictionary
([`tfl_schema()`](https://ichirio.github.io/tflspec/reference/tfl_schema.md)'s
keys: `label`, `stage`, `args` with each argument's `type` ...); its
arguments' names and defaults are its formals, an argument's description
its `@param`. The file is parsed, never run. A series with R functions
says its package in `series.yml`, `package: <name>` (a package source's
`DESCRIPTION` says the same); without `R/`, the definitions come from
that package installed (its help's `tflspec` section). A template sees
its own series' functions only; a function named as one of tflspec's
stops ("rename it"). A program calls them by their names; the study's
`study_setup.R` loads them
([`tfl_setup_program()`](https://ichirio.github.io/tflspec/reference/tfl_setup_program.md)).

## See also

[`tfl_series_list()`](https://ichirio.github.io/tflspec/reference/tfl_series_list.md),
`tflplanner::tfl_copy_templates()`

## Examples

``` r
d <- tempfile("series")
dir.create(file.path(d, "demo_v1"), recursive = TRUE)
writeLines(c("name: demo_v1", "label: Demo", "values:", "  max_rows: 30",
             "descriptions:", "  max_rows: The most rows a page holds."),
           file.path(d, "demo_v1", "series.yml"))
tfl_series_dir("demo_v1", dir = d)
#> [1] "/tmp/RtmpPsVYmL/series1a73147f2161/demo_v1"
tfl_series_read("demo_v1", dir = d)$values
#> $max_rows
#> [1] 30
#> 
tfl_series_read("demo_v1", dir = d)$descriptions
#>                      max_rows 
#> "The most rows a page holds." 
unlink(d, recursive = TRUE)
```
