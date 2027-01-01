# Convert a study's definition sheets to the YAML spec

Reads the definition files of a study folder as tflplanner wrote them –
`study.yml`, `spec/table_spec.xlsx`, `spec/report_spec.xlsx`,
`spec/ard_definition.json`, `spec/listing_figure_spec.xlsx`,
`spec/figures/<id>.yml` – and writes the YAML spec to `to`: `study.yml`,
`spec/data.yml`, `spec/defaults.yml` (the study's code lists),
`spec/toc.yml` and one `spec/outputs/<id>.yml` a report. The sheets hold
reports only: nothing is written into a copy of a series (`to`'s
`spec/series/<series>/templates/`), and a row with no `output_id` on the
page and table sheets (a study-wide look row) is an old form that stops
– a look is edited per series, in that series' copy
(`page_standard.yml`, `style_table.yml`). (The `tokens` sheet's rows
with no report are the study's own values, `study.yml`'s `tokens:`:
kept.) Each report names its template: its kind's page and look of a
series
(`template: {name: [<series>/page_standard, <series>/style_table]}`) or
the template its `template` cell names; a report on the templates sheet
its template. A report's style is the `template` cell of its row on the
`report` sheet (`tflspec_v1/page_small | tflspec_v1/style_table`),
written back as it is; a blank cell is its kind's style of the series.
The `@<name>` rows of the page sheets (a page configuration of the
sheets) are an old form and stop. The `study` sheet's `rounding` is the
study's `spec/options.yml` `rounding:`, which keeps its `tokens:`. A
condition is R text in the sheets, whatever form the YAML had (a map of
variable and value, `{AESER: Y}`, is its R condition there); written
back it is `!r` text, one `!r` for each condition of a list, not the
map. Loose files (a table and a report workbook alone) convert too:
`from` may be a folder holding them. A report key the sheets do not hold
– its `ai:`, the AI's assumptions and points to confirm – is kept from
the report's file in `to` it writes over.

## Usage

``` r
tfl_convert_sheets_to_yaml(
  from,
  to,
  content_fn = NULL,
  overwrite = FALSE,
  series = NULL
)

tfl_yaml_from_sheets(
  sheets,
  to,
  content_fn = NULL,
  overwrite = FALSE,
  series = NULL
)
```

## Arguments

- from:

  The study folder (or a folder of the definition files).

- to:

  The folder to write to (made if missing; `spec/` under it).

- content_fn:

  A function `(spec, output_id)` returning a list of
  [`tfl_item()`](https://ichirio.github.io/tflspec/reference/tfl_r.md)
  for a table (a report's `output_id`). `NULL`: the package's own bridge
  from the sheets to the layers (`.plan_content_from_sheets()`) when it
  is there, else none.

- overwrite:

  Write over files already in `to`?

- series:

  The series whose styles a report with a blank `template` cell names
  (`<series>/page_standard`, and for a table or a figure its
  `style_table` or `style_figure`); nothing is written into it. `NULL`
  (the default): the one series `to` has copied. It is looked for only
  when a report's `template` cell is blank: then none copied, or
  several, stop.

- sheets:

  The definition as objects, a list: `table` (a `tfl_table_spec`, or its
  sheets; the report sheets with them), `planner` (tflplanner's
  `_tflplanner` sheet: the report list and the setup code), `ard` (the
  ARD sheets), `listing` (`listings`, `listing_cols`), `figures` (a
  figure's design list, by id), `study` (study.yml's fields),
  `templates`, `template_rows` and `template_maps` (the template
  reports:
  [`tfl_sheets_from_yaml()`](https://ichirio.github.io/tflspec/reference/tfl_sheets_from_yaml.md);
  an argument named on `template_maps` is its `template_rows` row's
  YAML, and so are the report's own `data:` rows, `analysis:` and
  `content:` cards (`.data`, `.analysis`, `.content`; sheets without
  them: those of the report's file already in `to`); one named there
  without that row (sheets made before) is taken from the report's file
  already in `to`, else named in a warning of class
  `tflspec_sheets_not_kept` and a note), `study_codelists` (the study's
  code lists, written to `spec/defaults.yml` `codelists:`, each in its
  `order`; without it, the lists of the `spec/defaults.yml` already in
  `to`, else the lists the reports refer to named in a warning and a
  note), `study_options` (`tokens`: the company's tokens of
  `spec/options.yml`), `not_converted`
  ([`tfl_sheets_from_yaml()`](https://ichirio.github.io/tflspec/reference/tfl_sheets_from_yaml.md)'s
  notes on what the sheets could not hold: listed in
  `_not_converted.yml` too, with one message saying how many). What the
  app holds, or what the workbooks read as.

## Value

Invisibly, a list: `to`, `files` (paths written), `not_converted` (a
data frame: `output`, `sheet`, `row`, `column`, `reason`, `value`).

## Details

A table's `content:` (its layers) is made by
`content_fn(spec, output_id)` – the bridge from the sheets to the plan's
layers; without one, the content is left empty and said so in
`_not_converted.yml`. Cells that hold R (`where`, `derive`, `args`,
`post`, `code`, `when`) are kept as `!r` text and listed; `(none)`
becomes `!unset`.

Use, in R:“\`r r \<- tfl_convert_sheets_to_yaml("C:/studies/ABC-101",
"C:/studies/ABC-101-yaml") r\$files \# what was written r\$not_converted
\# what was not, or changed form (also \_not_converted.yml)
tfl_read_outputs(r\$to) \# the reports, read back

## Examples

``` r
from <- tempfile(); to <- tempfile(); to2 <- tempfile(); dir.create(from)
book <- file.path(from, "table_spec.xlsx")
file.copy(system.file("extdata", "ard-spec", "DM.xlsx", package = "tflspec"),
          book)
#> [1] TRUE
r <- tfl_convert_sheets_to_yaml(from, to, series = "tflspec_v1")
names(tfl_read_outputs(r$to))  # the reports, read back
#> [1] "DM"
head(r$not_converted)          # what was not carried over as it was
#> [1] output sheet  row    column reason value 
#> <0 rows> (or 0-length row.names)
# the same from sheets already in R
sheets <- list(table = tfl_read_table_spec(book))
tfl_yaml_from_sheets(sheets, to2, series = "tflspec_v1")
unlink(c(from, to, to2), recursive = TRUE)
```
