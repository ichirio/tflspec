# A report's problems as the review's table, and the key of its result

`tfl_check_findings()` gives what
[`tfl_check_spec()`](https://ichirio.github.io/tflspec/reference/tfl_check_spec.md)
finds for the reports asked for, in the table
[`tfl_review_spec()`](https://ichirio.github.io/tflspec/reference/tfl_review_spec.md)
has – the same columns, so one screen shows both – and nothing but the
rows: no attributes to read. A row is a problem that stops the report's
code (`level` `"error"`), one to look at (`"check"`: a warning or a note
of the check) or one the person decides by hand (`"hand"`: what the AI
marked to confirm). The `rule` of a row is the check's own K-number
(`"K27"` ...) where the check knows it when it makes the row, else
`"CHECKW"` for a warning and `"CHECK"` for the rest; `sheet`, `row` and
`field` name the place in the report, in the words
[`tfl_review_spec()`](https://ichirio.github.io/tflspec/reference/tfl_review_spec.md)
uses for it (`"analyses"` with the analysis's id and the field,
`"cells"` for a `plan_cells()` card, `"header"` with the line,
`"codelists"` with the list ...), so a screen can open the step and the
card. A problem of the study as a whole has `output_id` `NA`.

## Usage

``` r
tfl_check_findings(
  study,
  output_id = NULL,
  data = FALSE,
  study_wide = NULL,
  reports = NULL,
  keep_data = FALSE
)

tfl_check_key(study, output_id = NULL, reports = NULL)
```

## Arguments

- study:

  A study as the app has it: a
  [`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md)
  object (edits not saved are in it) or the study's folder. The reports
  are the files of its `spec/outputs/`, unless `reports` gives them.

- output_id:

  The reports to check; `NULL` for every report.

- data:

  `FALSE` (default): the subjects' data is not read, and a problem that
  needs it is not made. `TRUE`: the data is read (as the study's
  `adam_levels` say, as in
  [`tfl_check_spec()`](https://ichirio.github.io/tflspec/reference/tfl_check_spec.md))
  and those problems are made too.

- study_wide:

  Whether the rows of the study as a whole (its own `!r` values, its
  code lists, its data rows) are made too, once whichever reports are
  asked for. `NULL` (default): yes when `output_id` is `NULL`. A screen
  that asks report by report asks for them once, with
  `output_id = character()`.

- reports:

  Reports not saved yet: a list of
  [`tfl_output()`](https://ichirio.github.io/tflspec/reference/tfl_r.md)
  objects (a named list by id, or a plain list). They stand in place of
  the files' reports of the same id, and a report with a new id is one
  more.

- keep_data:

  `FALSE` (default): each dataset the call reads is read once and let go
  when the call ends. `TRUE`: the datasets stay in memory for the next
  calls (whole files; a file whose size or time changed is read again);
  a call with `keep_data = FALSE` lets them go.

## Value

`tfl_check_findings()`: a data frame of class `tfl_review`, as
[`tfl_review_spec()`](https://ichirio.github.io/tflspec/reference/tfl_review_spec.md)
gives (`output_id`, `level`, `area`, `sheet`, `row`, `field`, `message`,
`template`, `hint`, `rule`, `draft`, `args`, `fix`), one row a problem,
errors first; zero rows when the reports have none. `tfl_check_key()`: a
named character vector, a text of 16 characters for each report, named
by its id.

## Details

`tfl_check_key()` gives, for each report, one short text: the same text
as before means that what the check reads is the same, so a result kept
under it still holds. The text is made from the report, the study's own
files and parts the check reads (its settings, options, defaults, data
rows and populations, code lists, table of contents), the report's
series copy – its templates, styles, cards and the company's own
functions – and the installed versions of tflspec and the packages the
check calls. It does not read the subjects' data.

## See also

[`tfl_check_spec()`](https://ichirio.github.io/tflspec/reference/tfl_check_spec.md),
[`tfl_review_spec()`](https://ichirio.github.io/tflspec/reference/tfl_review_spec.md)

## Examples

``` r
d <- system.file("extdata", "spec-yaml", package = "tflspec")
tfl_check_findings(d)
#> <tfl_review> 2 errors, 3 to check, 0 to set by hand
#>   error CHECK T-14-1-1     analysis_data | adsl_sub | from: analysis_data T-14-1-1 / adsl_sub: `from` ADSL is neither a dataset of the study nor an analysis data of the report (datasets: ).
#>   error CHECK T-14-1-1     analysis_data | adsl_sub | population_id: analysis_data T-14-1-1 / adsl_sub: population SAF is not in `populations`
#>   check CHECK T-14-1-1     page |  | tokens$OUTPUT_POPULATION: the header prints "Safety Analysis Set" ({OUTPUT_POPULATION}, written in the report's `tokens:`) and the analysis set of the report's data is "SAF". Check the text, or remove it from `tokens:`: the header then prints the label of the data's set.
#>   check CHECKW T-14-1-1     titles: the study's header prints the report's label, title and population already ({OUTPUT_LABEL}, {OUTPUT_TITLE}, {OUTPUT_POPULATION}): `page: titles` prints them twice. Remove `page: titles`; `label:` and the analysis set (the subjects data row's `population:`, or the template's `population`) fill the header.
#>   check K29  T-14-1-1     tokens | COMPANY: {COMPANY} prints "Sample Pharma", the series' sample value. Give the real one in the study's spec/options.yml (`tokens:`), or in the report's `tokens:`.
tfl_check_key(d)
#>           T-14-1-1 
#> "8e04115a504f48e1" 
```
