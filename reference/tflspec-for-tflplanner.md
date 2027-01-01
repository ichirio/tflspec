# tflspec functions tflplanner uses

The AI kit, which moves to tflplanner, and tflplanner's study review
(the rules against the study's data and its ARD run) call these tflspec
functions (and read these objects). They are internal: their names and
arguments may change at any time, and no one else should use them. The
list will get shorter.

## Usage

``` r
tfl_report_printed_titles(spec, output_id, fill = TRUE)

tfl_reports_printed_titles(spec, output_ids = NULL, fill = TRUE)

tfl_template_data_fields(
  template,
  series_dir = NULL,
  report = NULL,
  study = NULL
)
```

## Arguments

- spec:

  The study: its folder (the one with study.yml), or the study read with
  [`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md).

- output_id:

  The report's id, a single string.

- fill:

  `TRUE` (default) or `FALSE`: the lines with their tokens filled, or
  the tokens' bare values.

- output_ids:

  The reports' ids, a character vector; `NULL` (default) every report of
  the study.

- template:

  The template, `"<series>/<template>"` (e.g. `"tflspec_v1/f_km"`); with
  `series_dir`, also its bare name.

- series_dir:

  `NULL` (default): the series found as a report's is
  ([`tfl_series_dir()`](https://ichirio.github.io/tflspec/reference/tfl_series_dir.md));
  else the series' folder (a study's copy, `spec/series/tflspec_v1`).
  Not used with a `report`: the template is then read as
  [`tfl_template_resolve()`](https://ichirio.github.io/tflspec/reference/tfl_template_resolve.md)
  reads it (`study` gives the study's copy).

- report:

  `NULL` (default): the map as above. A report SPEC (a list or its file,
  as
  [`tfl_template_resolve()`](https://ichirio.github.io/tflspec/reference/tfl_template_resolve.md)
  takes it): the map has four columns more, `filled`, `state`, `missing`
  and `note`, for the screen: each field's value with the report's
  arguments put in (below).

- study:

  The study, as
  [`tfl_template_resolve()`](https://ichirio.github.io/tflspec/reference/tfl_template_resolve.md)
  takes it (for a `report`); `NULL`: none.

## .ch_frame() and .ch_lines()

A column header's cells, and the line each cell stands on, for a header
card that locks lines by the rule of `col_header`'s check.
`.ch_frame(cells)`: `cells` is a list of cell maps (`line`, `cols`,
`span`, `text`, and `align`, `bold`, `border_top`, `border_bottom` when
set), as a template or a report writes them (a plan_col_header()'s
`header`), or such a data frame; the value is a data frame of those
eight text columns, `NA` where a cell sets none.
`.ch_lines(frame, keys, must = character())`: `frame` is that data
frame; `keys` the table's column variables as a character vector, the
outermost first (a plan's column variables, `table_plan(cols = )` in
order); `must` the columns a cell has to sit on (the risk difference's,
`"risk_diff"`), none by default. The value is a data frame (`line`,
`variable`): a row for each key (or `must` column) a cell of the line
names, by a span of its name or `{col}` / `{col1}` in the text; one row
with `NA` for a line that names none.

## .where_to_r() and .where_to_map()

A condition written as a map of variable and value (`{AESER: Y}`,
`{AESEV: [MODERATE, SEVERE]}`, `~` a blank) and the R it says.
`.where_to_r(map)`: `map` a named list (the YAML map as read: a text, a
number, a list of them, NULL for `~`); the value is the R condition as
one text, the variables joined with `&`; an error with the way to write
it for what a map may not hold. `.where_to_map(r)`: `r` a condition as R
text; the value is the map it says, or NULL when it does not fit one (a
range, "not", an "or" across variables, a function, one variable twice).
It reads the blank forms `is.na(X) | X == ""` and
`X %in% c("Y", NA, "")`. A map made into R and back is the same map (a
"007" stays text, 1 a number). `.where_in(w)`: a data row's `where` as
the file writes it (a map, a list of maps and `!r` texts, one `!r`) as
the report holds it: the condition as R, with the form it was written in
beside it, so that the file is written again as a map while the R is the
one the map says; a changed condition is a new value and has no form.

## tfl_report_printed_titles()

One report's printed titles, for tflplanner: its AI check of the printed
titles (K05) and the combined RTF's table of contents
([`tfl_combine_rtf()`](https://ichirio.github.io/tflspec/reference/tfl_combine_rtf.md))
read the same lines. A character vector, one element a line.

- `fill = TRUE`: the lines as printed, as
  [`tfl_combine_rtf()`](https://ichirio.github.io/tflspec/reference/tfl_combine_rtf.md)'s
  TOC line reads them: the lines of the page's header or titles that
  print the report's own tokens (`{OUTPUT_LABEL}`, `{OUTPUT_TITLE}`,
  `{OUTPUT_POPULATION}`), their tokens filled (`"(Safety Population)"`),
  then the page's own `titles` lines; a line whose token is empty left
  out, a line given twice kept once.

- `fill = FALSE`: the bare values of the report's own tokens the page
  prints (`"Safety Population"`), in the order the page names them, then
  the page's own `titles` lines; none when the page prints none of the
  report's own tokens or the report cannot be resolved.

Whether a study's header prints the titles at all (the AI kit's
`titles_in_header`) is the caller's to check.

## tfl_reports_printed_titles()

The printed titles of several reports, or of every report, in one call
(tflplanner's K05 over a study): the study's reports are read once. A
named list, never simplified: its names the ids in the order given
(`output_ids = NULL`: every report, in
[`tfl_read_outputs()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md)'s
order), each element what `tfl_report_printed_titles(spec, id, fill)`
gives ([`character()`](https://rdrr.io/r/base/character.html) when the
report prints none). A report that fails (an id the study has not, a
report that cannot be read or fails even as read) stops no other: its
element is the condition, of class `tflspec_printed_titles_error` (an
`error`), its message naming the id. The call stops only on a bad `spec`
or `fill`, or `output_ids` neither a character vector nor `NULL`.

## tfl_template_data_fields()

The data card's map of a series template's data rows (the data card of
tflplanner's screen): one row a field of each data row of the template's
definition (its `extends:` chain folded), the template's rows in their
order, a row's fields in the order of the data row's definitions, `id`,
`from`, `population`, `subjects_in`, `subjects_by`, `where`, `add`,
`join`, `derive`, `keep`, `levels`, `distinct`, `arrange`, `then`,
`code` (a key not in the list, such as `when`, after them, as the row
writes it). A data.frame with the columns:

- `order`: 1 .. n, the order above.

- `row_id`: the data row's `id`.

- `kind`: `"subject"` for a row with `population` (the subjects), else
  `"records"` (a row with `subjects_in`, or one made from another row).

- `field`: the row's key.

- `item`: for a `where` list (its conditions joined by `&`), 1 .. k, a
  map row each condition, in the list's order; `NA` for any other field
  (a `where` of one condition included).

- `input`, `tier`, `rows`, `default`, `default_kind`, `label_en`,
  `label_ja`: the key's GUI type, display attribute, the kind of data
  row it is for (`subject`, `records`, `all`), what a blank key is (a
  list column, as
  [`tfl_arg_defs()`](https://ichirio.github.io/tflspec/reference/tfl_arg_defs.md)
  gives it: `subjects_in` `"adsl_sub"`, `subjects_by` the study's
  `keys: id`, else USUBJID) and label, from the data row's argument
  definitions (`tfl_arg_defs(fn = "data")`): `tier` `required` or `key`
  shown on the card, `usual` or `other` folded; `NA` for a key with no
  definition (such as `when`).

- `text`: the value as written (`!r` code as its text): a list's
  elements joined by `", "`, a map's entries written `name: value` and
  joined by `", "`, nothing `""`, `!series key` and `!unset` as written.

- `params`: a list column, the template's params the field reads, in the
  order met: its own `{name}`s of a param, then those its computed
  values read.

- `via`: a list column, the computed values (`derive:`) the field reads,
  itself or through another computed value; none when it reads none.

- `edit`: `"param"` when the text is exactly one `{name}` of a param
  (the card edits that param's value); `"part"` when the field reads
  params besides fixed text, or through a computed value (the card edits
  the params in place); `"fixed"` when it reads none (shown read-only).

A `{name}` that is neither a param nor a computed value of the template
adds to neither `params` nor `via`.

With a `report` the template's rows (a row the report adds is not in the
map) have these columns more:

- `filled`: the value with the report's arguments put in (the report's
  value of an argument, else the template's default), as text like
  `text` (R code as its text, a `then` as one text with its line ends;
  for a `where` of several conditions one `filled` for each, as `text`
  has). For `where` and `then` it is the template's own part: **the
  program runs `filled` plus what the report adds** (its own conditions
  and its `then`, 1-10-17-4 and -5), which a map of the template's rows
  does not hold. For any other key a report overwrites (1-10-17-1), it
  is the report's value. `NA` when there is no value to give.

- `state`: `"filled"` (the value is made; a field that reads no argument
  is `"filled"` with `filled` = `text`), `"default"` (it reads
  arguments, and the report gave none of them: all from the template's
  defaults), `"missing"` (an argument it reads is required and has no
  value yet), `"error"` (an argument or a computed value it reads cannot
  be made: the report's value does not fit, or the computed value
  stops), `"unset"` (the report wrote `!unset` for the key, 1-10-17-4
  and -5).

- `missing`: a list column, the arguments with no value it reads;
  `note`: the message of the error for `"error"`, else `NA`.

Nothing stops for one argument or computed value that fails: its fields
are `"error"` or `"missing"` and the others are made as usual. A report
that cannot be read at all makes every field `"error"`.
