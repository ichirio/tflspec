# Write a workbook's study-wide look into a series

A company standard kept as a workbook says its look in the rows with a
blank `output_id` of the page and table sheets: the page (paper,
margins, font and size), the running header and footer lines, and the
table cards every table starts from (cells, stub, blank rows, column
header, columns, style). Those rows used to be copied into each study's
defaults; a look is now a series' (a study takes it by copying the
series: tflplanner::tfl_copy_templates()). This writes those rows into
the files of one series:

## Usage

``` r
tfl_series_look_from_sheets(sheets, series_dir)
```

## Arguments

- sheets:

  The sheets list as
  [`tfl_yaml_from_sheets()`](https://ichirio.github.io/tflspec/reference/tfl_convert_sheets_to_yaml.md)
  takes it. Only `sheets$table` is read: the table spec's sheets, a
  named list of data frames (or a
  [`tfl_table_spec()`](https://ichirio.github.io/tflspec/reference/tfl_table_spec.md),
  [`tfl_read_table_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_table_spec.md)
  of the workbooks) – `page`, `report`, `header`, `footer`, `titles`,
  `footnotes`, `tokens`, `tables`, `variables`, `cells`, `digits`,
  `layout`, `columns`, `style`, `cell_styles`, `col_header` – each with
  its columns as the table spec names them; its rows with a blank
  `output_id` (`NA` or `""`; a sheet with no `output_id` column: all its
  rows) are the ones written. The page font and size are the `page`
  row's `font` and `font_size_half_points`. For a company workbook:
  `list(table = list(header = <its default header rows>, footer = ..., page = ...))`.
  The other elements (`ard`, `planner`, `listing` ...) are not read.

- series_dir:

  The folder of one series, a copy of a series (its `series.yml` and
  `templates/`): the one written into; nothing else is looked for.

## Value

Invisibly, a list: `paths` (the files set, each as it now is),
`not_converted` (a data frame: `sheet`, `item`, `reason`).

## Details

- the page rows (`page`, `report`, `header`, `footer`, `titles`,
  `footnotes`) are the `page:` of `templates/page_standard.yml`,
  complete (the series' standard page style; its other page style,
  `page_small`, is left as it is). A band's lines are its `first` block,
  but the lines numbered above every report row's line of that band in
  the sheets, which are its `last` block (a report's own lines print
  between the two);

- the table rows are the `content:` of `templates/style_table.yml`,
  complete: the cards, each with its `id:` (`cells`, `stub` ...; a
  report's card of the same id replaces it). A table's making card
  `normalize_ard()` is not written for it: every table's content starts
  with one; a `normalize_ard()` the rows give arguments to is written,
  first.

`series.yml` is not changed: no row of the sheets is a series value. The
rest of each file stays as it is; a file already as it would be written
is not written again, so a second call with the same sheets changes
nothing.

What is not a series' look is left out, each listed in `not_converted`:
the report rows (a report's rows are its own file,
[`tfl_yaml_from_sheets()`](https://ichirio.github.io/tflspec/reference/tfl_convert_sheets_to_yaml.md);
how many is said in the message), the tokens (the `tokens` sheet's rows
with no report are a study's: its own in `study.yml` `tokens:`, a
company's – `COMPANY`, `STATUS` – in its `spec/options.yml` `tokens:`),
a sheet or a column the table spec has not got, the `study` sheet's
settings and the report sheet's `file` and `program` (a study's), the
rows of a page configuration of the sheets (`@<name>`, an old form: a
series' other style is a definition file of the series,
`templates/<name>.yml`) and a page column that is no page setting. One
message says what was written and what was left out.

## See also

[`tfl_yaml_from_sheets()`](https://ichirio.github.io/tflspec/reference/tfl_convert_sheets_to_yaml.md)
(the reports of the sheets),
[`tfl_series_dir()`](https://ichirio.github.io/tflspec/reference/tfl_series_dir.md).

## Examples

``` r
# a study with its copy of the series tflspec_v1
d <- file.path(tempdir(), "series-look")
dir.create(d, showWarnings = FALSE)
file.copy(system.file("extdata", "spec-yaml", package = "tflspec"), d, recursive = TRUE)
#> [1] TRUE
d <- file.path(d, "spec-yaml")
# a company workbook's study-wide rows: its header, footer and font size
sheets <- list(table = list(
  header = data.frame(output_id = NA_character_, line = c("1", "2"),
                      left = c("Example Pharma", "Protocol: {STUDY_ID}"),
                      right = c("DRAFT", "Page {PAGE} of {TOTAL_PAGES}")),
  footer = data.frame(output_id = NA_character_, line = "1",
                      left = "{PROGRAM}", right = "{DATETIME}"),
  page = data.frame(output_id = NA_character_, font = "Arial",
                    font_size_half_points = "18")))
r <- tfl_series_look_from_sheets(sheets, file.path(d, "series", "tflspec_v1"))
#> tfl_series_look_from_sheets(): the study-wide rows into tflspec_v1: page_standard.yml.
#>   0 report row(s) ignored (a report's rows are its own file: tfl_yaml_from_sheets()).
#>   Tokens left out (a study's, not a series' look: its own in study.yml `tokens:`, a company's in its spec/options.yml `tokens:`): none.
#>   0 item(s) not converted: `not_converted`.
basename(r$paths)
#> [1] "page_standard.yml"
# a report on the series' page_standard takes that page
o <- tfl_read_outputs(d)[["T-14-1-1"]]
o$template$name
#> [1] "tflspec_v1/page_standard+style_table"
pg <- tfl_resolve_output(o, tfl_read_study_spec(d))$page
pg$header[["1"]]
#> $left
#> [1] "Example Pharma"
#> 
#> $right
#> [1] "DRAFT"
#> 
unlink(dirname(d), recursive = TRUE)
```
