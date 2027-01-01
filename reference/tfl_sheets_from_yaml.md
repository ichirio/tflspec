# The YAML spec as sheets

`tfl_sheets_from_yaml()` reads a study's YAML spec and gives the sheets
the workbooks held: for the app's grids and for the generators that
still read sheets. The sheets hold reports only: a report's rows are its
own (the files as written, not layered – the sheets' readers layer them
as they always did), and the study's look (its copied series'
`page_standard` page and `style_table` cards) is no row with a blank
`output_id`: a look is edited per series, in that series' copy. (The
study's own tokens, `study.yml`'s `tokens:`, are the `tokens` sheet's
rows with a blank `output_id`.) `tfl_sheets_from_spec()` does the same
from a spec already read (or changed in memory, not written yet):
`tfl_sheets_from_yaml(dir)` is
`tfl_sheets_from_spec(tfl_read_study_spec(dir), tfl_read_outputs(dir))`.

## Usage

``` r
tfl_sheets_from_yaml(dir, templates = c("sheet", "expand"))

tfl_sheets_from_spec(
  study,
  outputs,
  templates = c("sheet", "expand"),
  groups = c("content", "codelists", "report", "ard", "listing", "figures", "study")
)
```

## Arguments

- dir:

  The study folder (or its `spec/`).

- templates:

  What a report written as a template SPEC becomes. `"sheet"` (the
  default): one row of the `templates` sheet (and its `template_rows`,
  and its `conditions` as rows of the ARD's `conditions` sheet with
  `analysis_id` blank), by the template's name and arguments, as
  [`tfl_yaml_from_sheets()`](https://ichirio.github.io/tflspec/reference/tfl_convert_sheets_to_yaml.md)
  reads them back (an argument the cells cannot hold, and the report's
  own data rows, analysis and cards, as YAML: `template_maps`); the
  report's page parts, codelists and report row are the other sheets' as
  for any report. Nothing is expanded; a report is written out as its
  items only by
  [`tfl_template_to_spec()`](https://ichirio.github.io/tflspec/reference/tfl_template_to_spec.md),
  called on purpose. `"expand"`: the report is expanded first
  ([`tfl_template_to_spec()`](https://ichirio.github.io/tflspec/reference/tfl_template_to_spec.md))
  and its items are on the table and ARD sheets, for what is made from
  the items (the ARD, the preview).

- study:

  The study's spec, as
  [`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md)
  reads it.

- groups:

  Which sheets to make (all of them by default). `"content"`: the table
  sheets of `table` other than those below (`tables`, `variables`,
  `cells`, ...). `"codelists"`: `table$codelists`, `study_codelists`.
  `"report"`: `table`'s `report`, `page`, `header`, `footer`, `titles`,
  `footnotes` and `tokens`, `planner`, `templates`, `template_rows`,
  `template_maps`. `"ard"`, `"listing"`, `"figures"`: the element of
  that name. `"study"`: `table$study`, `study`, `study_options`. A group
  not asked for is not made (nor checked): it is there, with no rows
  (`study`: `NULL`), and `not_converted` says nothing of it. The sheets
  of the groups asked for are those of a call for all. The content group
  is the slow one (each table's items are read back).

- outputs:

  The reports, as
  [`tfl_read_outputs()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md)
  reads them: a list of `tfl_output` (as written, not resolved), named
  by id.

## Value

A list: `table` (the table and report sheets, with `study`: its key
`rounding` the study's, `spec/options.yml` `rounding:`, which
[`tfl_yaml_from_sheets()`](https://ichirio.github.io/tflspec/reference/tfl_convert_sheets_to_yaml.md)
writes back there), `planner` (the `_tflplanner` sheet: the report list
and the setup), `ard` (the ARD sheets), `listing` (`listings`,
`listing_cols`), `figures` (a figure's design list, by id), `study`
(study.yml's fields), `templates` and `template_rows` (the template
reports; with `templates = "expand"` both are empty), `template_maps`
(`output_id`, `param`: a template report's arguments the other cells
cannot hold – a map, a list of maps such as `col_header`, an explicit
`~` – each one `template_rows` row whose `value` is the argument as
YAML; and the report's own `data:` rows, `analysis:` and `content:`
cards, as the params `.data`, `.analysis` and `.content`, each its key's
YAML), `study_codelists` (the study's code lists, `spec/defaults.yml`
`codelists:`: `name`, `value`, `label`, `order`, a code a row, `label`
blank when the list has none), `study_options` (`tokens`:
`spec/options.yml`'s company tokens, which the default rows show and
[`tfl_yaml_from_sheets()`](https://ichirio.github.io/tflspec/reference/tfl_convert_sheets_to_yaml.md)
keeps out of study.yml), `not_converted` (what the sheets cannot hold).

## Details

A report written as its own items names the styles of the study's series
it is written on, its page and its look
(`<series>/page_standard | <series>/style_table`, several names by " \|
"): the `template` cell of its row on the `report` sheet, always filled,
which
[`tfl_yaml_from_sheets()`](https://ichirio.github.io/tflspec/reference/tfl_convert_sheets_to_yaml.md)
writes back (a blank cell: its kind's style of the study's series). A
report on another template is a row of the `templates` sheet.

## Examples

``` r
d <- system.file("extdata", "spec-yaml", package = "tflspec")
sh <- tfl_sheets_from_yaml(d)
sh$planner$output_id
#> [1] NA         "T-14-1-1"
# the same from the spec in memory, a title changed and not written
s <- tfl_read_study_spec(d)
outs <- tfl_read_outputs(d)
outs[["T-14-1-1"]]$label <- "Demographics (draft)"
tfl_sheets_from_spec(s, outs)$planner$description
#> [1] "(every report)"       "Demographics (draft)"
```
