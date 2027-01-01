# Check a study's SPEC against the packages installed: one call

Everything tflspec can say about a study's reports before their programs
run, in one table, each row at one of three levels:

## Usage

``` r
tfl_check_spec(
  study,
  output_id = NULL,
  build = FALSE,
  adam = TRUE,
  tokens = NULL,
  standards = NULL
)
```

## Arguments

- study:

  A study read with
  [`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md),
  or its folder.

- output_id:

  The reports to check; `NULL` for every report.

- build:

  `TRUE`: each report the checks above pass is also built – its data
  read, its ARD made, its table, listing or figure object made and laid
  out as
  [`tfl_run_output()`](https://ichirio.github.io/tflspec/reference/tfl_run_output.md)
  does, into a temporary RTF that is removed – so that a report with no
  row can be made; one that cannot has an `error` row, `part` `"build"`.
  A data row whose conditions (the template's and the report's, added
  together) leave no record is a `warning` row, item `"data.where"`,
  with the conditions and whose each is. A few seconds a report. `FALSE`
  (default): the checks above only.

- adam:

  Where the data for the data check come from. `TRUE` (default): the
  study's own datasets, from the paths of `spec/data.yml` (from the
  study folder), read as the study's program reads them and only when
  needed: a study with no `!=` condition and no n of subjects reads no
  data, and a dataset is read once. `FALSE` (or `NULL`): no data check.
  Or the ADaM data
  ([`tfl_read_adam()`](https://ichirio.github.io/tflspec/reference/tfl_read_adam.md):
  a folder or a named list of data frames). The check: a condition of
  the ARD definition (a `where` of the populations, records, analysis
  data or analyses) that holds `var != value` is looked at in the
  dataset it applies to: where `var` has NA there, the condition drops
  those rows (a filter keeps only TRUE), and a `warning` row (`part`
  `"ard"`) gives the count and the form that keeps them,
  `!var %in% value`. No study folder, a dataset whose file is not there
  or is not listed, or a variable not in the dataset: no row. The
  generated code is not changed. The same data check a table's header N
  (its `BIGN` analysis, from whatever data or population it names)
  against its counts: an analysis that groups by BIGN's variable and
  reads another dataset, whose data does not take the variable from the
  subjects (`add`), gives a `warning` row when the two data carry the
  variable and its value differs for a subject (the subject counted
  under one group in the N, another in the rows). Only a table whose
  header shows the N (`{n}` in a column header that gives no values of
  its own) is looked at, and only the datasets of such tables are read.
  And an analysis whose n is a count of subjects (`continuous`,
  `categorical`, `dichotomous`, `missing`, `mean_ci`, `proportion_ci`):
  after its data's steps that can be run here (the conditions, a
  `derive` of `NAME = expression`, `arrange`, `distinct`), a group of
  its by, strata or per where a subject has more than one record gives a
  `warning` row with the number of such groups, one of them, and what to
  check (the subject variable, the group variables, the data row's
  where, duplicates in the data). Not for the methods that count records
  or events or each subject once themselves, data with no subject
  variable, or a step that cannot be run here (`then`, `code`, condition
  rows). And a data row's `subjects_by`: a column of it that is not in
  the row's data or in the data of its `subjects_in`, where the columns
  are known here, is an `error` row naming the data row.

  A key a file does not take (`study.yml`, a report file,
  `defaults.yml`'s `options.yml`: the closed list) is an `error` row of
  part `"file"`, its item the file and the key's path
  (`study.yml: settings: rouding`), its message what to write instead;
  the study is checked as read without it, and a report with one is not
  checked further.

- tokens:

  A named list of text, `list(OUTPUT_SECTION = "Demographics")`: tokens
  of every report's own layer, the same layer as its top-level `tokens:`
  (see
  [`tfl_report()`](https://ichirio.github.io/tflspec/reference/tfl_report.md)).
  A name in both a report's `tokens:` and `tokens =` is an `error` row
  of that report.

- standards:

  The company's inputs the reports are checked with, as
  [`tfl_ard_program()`](https://ichirio.github.io/tflspec/reference/tfl_ard_program.md)
  takes them: a list with any of `ard_methods`, `ard_statistics`,
  `code_templates` (each a data frame or the path of its part file) and
  `settings`; one left out is tflspec's own
  ([`list()`](https://rdrr.io/r/base/list.html): all of them). `NULL`
  (default): the study's copied standard, the part files of its series'
  copy (`spec/series/<series>/ard_methods.yml` ...). Each part file is
  read against its keys: one that does not read is an `error` row of
  part `"file"` (`output_id` `NA`, `item` the file), and the reports are
  checked with tflspec's own for that part. A report that needs a part
  the study's copy of its series does not have has a row of its own that
  names the file. The `options.yml` of the study's series copies is
  checked against its keys too. A report's analysis may name a method
  the standard's `ard_methods` defines.

## Value

A data frame, one row a problem: `output_id` (`NA` for the study's ARD
definition as a whole and the study's own rows), `part` (`"file"`,
`"study"`, `"ard"`, `"content"`, `"program"`, `"figure"`, `"codelists"`,
`"build"`), `item` (the file, the analysis, the function and argument,
the figure's part and field, or the code list's column), `level`
(`"error"`, `"warning"`, `"note"`, `"check"`), `message` and
`settled_by`: `"user"` for a row only the user can settle (the company's
own `COMPANY` still the series' sample word, say), `""` for every row a
rewritten report can settle. Its attributes: `versions`, a data frame of
the key packages (`package`, `installed`, `NA` when not installed);
`ids`, the reports checked (the OK ones too); `kinds`, each report's
kind, named by id; `outputs_dir`, the folder the report files are in,
from the study folder.

## Details

- `error`: the file cannot be read as a SPEC (its YAML, or a key or a
  value the schema does not have, an analysis the ARD definition
  refuses): the report cannot be copied into the study;

- `warning`: the SPEC reads, but a program that runs cannot be written
  from it (the ARD program or the table's code stops; a content function
  the installed rtfreporter does not have yet; with `adam`, a `!=`
  condition that drops the rows where its variable is NA; a table whose
  header N and counts give a subject different groups; a report's own
  code list, for a column the study's `adam_meta` maps, with a code the
  define's code list does not have, `part` `"codelists"` – codes
  compared, not labels);

- `note`: the program is written all the same – an argument the
  installed cards / cardx does not know, a version to look at.

A report with no `error` and no `warning` row has its program written
(with `build = FALSE` the check does not run it, and does not read the
data: a wrong variable or value shows only in a build, `build = TRUE`).
What the AI marked to confirm (`ai: confirm`,
`tflplanner::tfl_ai_confirm()`) is a row of level `check`, apart from
the three: it does not keep a report from being adopted.
[`tfl_check_reports()`](https://ichirio.github.io/tflspec/reference/tfl_check_reports.md)
gives the three levels a report at a time, with its confirms;
[`tfl_check_fix_text()`](https://ichirio.github.io/tflspec/reference/tfl_check_fix_text.md)
writes, for a report at `error` or `warning`, the text to paste into the
agent's chat.

Each report is read and checked on its own: a file that cannot be read
is an `error` of that report (by its file's name) and stops no other.
The checks: each report's ARD definition against the installed cards /
cardx
([`tfl_ard_spec()`](https://ichirio.github.io/tflspec/reference/tfl_ard_spec.md),
written as its program,
[`tfl_ard_code()`](https://ichirio.github.io/tflspec/reference/tfl_ard_code.md)),
its content items against the schema and the installed rtfreporter
([`tfl_schema_check()`](https://ichirio.github.io/tflspec/reference/tfl_schema_check.md),
the items of an appended part too; its code written,
[`tfl_content_code()`](https://ichirio.github.io/tflspec/reference/tfl_content_code.md)),
and a figure's design against the installed ggplot2 and the version it
is written for, and the names its fields give
([`tfl_output_objects()`](https://ichirio.github.io/tflspec/reference/tfl_output_objects.md)):
a field that names an object made below it, a figure's field that names
an object nothing above its content makes (`wrap_plots`'s `plots`,
`ggsurvfit`'s `x`, a `data` or a `fit`), and a name given twice in a
report or that is a study dataset's or a function's are errors (`part`
`"names"` for the last two); an object the report names and nothing uses
is a note. The study's code lists a report names itself
([`tfl_study_refs()`](https://ichirio.github.io/tflspec/reference/tfl_study_refs.md):
a code list `{list: X}`, a code its `codes:` picks, a
`study$codelists$X` in its own R text) are looked up in the study's
(`spec/defaults.yml` `codelists:`): one the study has not got is an
`error`, `part` `"codelists"`, `item` the variable or the place of the R
text; a report whose code lists name one gets no other check (each would
stop on it). A template's default reference is not the report's and is
not checked: a list the study has not got is left out of it. A list the
study has with no code is empty: a reference to it is an error too,
saying so. The study's lists themselves (when every report is checked;
`output_id` `NA`, `part` `"study"`, `item` `"codelists: <list>"`): a
code twice is an `error` (the study reads its first label and still
opens), a code that is a number in the YAML (an unquoted `01`) a
`warning` to quote it. With `adam`, a report that uses text variables
the study has no code list of (an analysis's `by`, a categorical
analysis's `variables`) and no number variable for (`SEXN` for `SEX`)
gets one `note`, `part` `"codelists"`, `item` the variables: their order
is not set by a code list. One more `note` for the study (`output_id`
`NA`, `part` `"study"`, `item` `"codelists: <variables>"`) names all the
variables the checked reports use with no list, those with a number
variable too: a value nobody has does not appear. No note for a number,
a factor, or a variable with a list of the study, the series, the report
or the define. With `adam`, a `warning` (`part` `"ard"`) for a condition
of a data row, an analysis or a row of `t_event`'s `events` (a
template's default too) that compares a text variable with `==`, `!=` or
`%in%` and whose values neither the data nor the variable's code list
(the report's, else the study's) has (rule `"K36"`): it keeps no row,
and the message says which values there are. Not said for a form other
than these, a variable a step of the report makes, a `Y` where the data
has only `N` and blanks, or several values when one is known. With
`adam`, an `error` (`part` `"ard"`, rule `"K37"`) for a condition, as R
or as a map, that reads a variable the data lack, with the nearest name
there is; said only where the columns are known (no `code`, `then` or
`keep` step on the way, nothing outside the data like `x$y` or
`pkg::f`); and a `note` (rule `"K38"`) for a blank asked for (`~`) of a
variable that has none in the data. A report that gives a value to a
condition argument of its template (`where`, `subject_where`, every
`input: condition`) and does not read a variable the template's own
default condition reads gets a `warning` (`part` `"template"`, rule
`"K39"`) that shows the default no longer applied (`TRTEMFL == "Y"`);
the replacing itself stays. The packages' installed versions come with
it, as an attribute. A GUI's check button and the AI's run call it.

A table's column header N: a header text with `{n}` (and no `values` of
its own) takes each column's N from the report's `BIGN` analysis. A
report with no `BIGN`, or whose `BIGN` counts by no column variable of
the table, is a `warning` (`part` `"content"`, item
`"plan_col_header(header)"`): its header would print `N=NA`.

Every `!r` value of the SPEC is read as R once, by one walker; one that
does not read is an `error`, with the parser's message. It is read, not
run, by the kind of slot it fills: an item's argument by the schema's
kind (a guard takes `condition ~ text`), the fields of R of the ARD and
of data.yml by their own (`where` one condition, `args` a call's
arguments, `derive` pieces `name = expression` and `post` steps between
`|`, `code` and `then` R code); those fields are R whether or not they
are written `!r`. A report's value: `part` the report's key it is under
(`content`, `template`, `ard` ...), `item` its place
(`"content$plan_filter$args$where"`, `"ard$analyses$HR$code"`). The
study's own (study.yml `setup`, defaults.yml, data.yml's populations,
records and datasets), on a check of every report only: `output_id` NA,
`part` `"study"`, `item` the file and the place
(`"data.yml: populations$SAF$where"`). The ARD check's row and the
`program` warning for the same value are not given twice. A report's own
program (a file, not a SPEC value) is read by
[`tfl_check_code()`](https://ichirio.github.io/tflspec/reference/tfl_check_code.md)
(rule U01) on the review path.

## See also

[`tfl_check_reports()`](https://ichirio.github.io/tflspec/reference/tfl_check_reports.md),
[`tfl_check_fix_text()`](https://ichirio.github.io/tflspec/reference/tfl_check_fix_text.md),
[`tfl_ard_spec()`](https://ichirio.github.io/tflspec/reference/tfl_ard_spec.md),
[`tfl_schema_check()`](https://ichirio.github.io/tflspec/reference/tfl_schema_check.md),
[`tfl_study_refs()`](https://ichirio.github.io/tflspec/reference/tfl_study_refs.md)

## Examples

``` r
if (requireNamespace("haven", quietly = TRUE)) {
  # a study of the bundled ADSL, with one report
  d <- file.path(tempfile(), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  chr <- function(x) if (is.factor(x)) as.character(x) else x
  haven::write_xpt(as.data.frame(lapply(adsl, chr)), file.path(d, "adam", "adsl.xpt"))
  dir.create(file.path(d, "spec", "outputs"), recursive = TRUE, showWarnings = FALSE)
  writeLines(c("spec_version: 3", "study_id: STUDY", "title: Example study",
             "settings:", "  output_path: output/tfl", "  program_dir: programs/tfl",
             "  file: '{output_id}.rtf'",
             "keys: {id: USUBJID}"), file.path(d, "study.yml"))
  writeLines(c("datasets:", "  - {dataset: ADSL, level: ADaM, path: adam/adsl.xpt}",
             "populations:", "  - id: SAF", "    dataset: ADSL",
             "    where: !r SAFFL == \"Y\""),
             file.path(d, "spec", "data.yml"))
  writeLines(c("rounding: sas", "tokens: {COMPANY: Sample Pharma, STATUS: DRAFT}"),
             file.path(d, "spec", "options.yml"))
  tfl_write_output(
    tfl_output("T-DM", "table",
               template = list(name = "tflspec_v1/t_summary", population = "SAF",
                               by = "TRT01A", continuous = "AGE")),
    file.path(d, "spec", "outputs", "T-DM.yml"))
  p <- tfl_check_spec(d)
  p
  tfl_check_reports(p)
  attr(p, "versions")
}
#>       package   installed
#> 1     tflspec 0.0.24.9239
#> 2 rtfreporter  0.9.0.9000
#> 3       cards       0.9.0
#> 4       cardx       0.3.5
#> 5     ggplot2       4.0.5
```
