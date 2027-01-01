# Make a report's content, from its spec file, without its code

Runs what
[`tfl_content_code()`](https://ichirio.github.io/tflspec/reference/tfl_content_code.md)
writes: the same items, in the same order, each applied with
[`do.call()`](https://rdrr.io/r/base/do.call.html) – for a table, the
data's steps (`normalize_ard()`), `table_plan()` and its layers. The two
read one list of calls, so running the written code gives the same
object; it is the quick way for a preview, the app or an assistant's
check. A report whose content is its own code (`content: !r`) runs it,
after the data's steps, and gives what it leaves in `content`: a ggplot,
an rtfplot, a `table_plan`, a data frame or rtftable pages, or a list of
them, for any kind of report, as its program's `report_content()`
checks; anything else stops with an error of class
`tfl_content_contract` that names the report and what it gave.

## Usage

``` r
tfl_content_run(output, data, study = NULL)
```

## Arguments

- output:

  A report
  ([`tfl_output()`](https://ichirio.github.io/tflspec/reference/tfl_r.md)),
  resolved: one whose template is not applied yet
  ([`tfl_resolve_output()`](https://ichirio.github.io/tflspec/reference/tfl_resolve_output.md))
  is an error.

- data:

  The data the content starts from: the ARD (or the normalized ARD when
  the content has no `normalize_ard()` item). With `data.steps` (a
  table's Rework), the object the output names (`data.object`, `ard` by
  default): `data` is that object after the content's `normalize_ard()`
  (as it is when the content has none), and the steps start from `data`.
  For a figure, a named list of the objects its code reads: the datasets
  by their names in lower case (`adtte`), and `ard`. For a report whose
  content is its own code, a named list of the objects it reads, by
  name: the report's analysis data (`ard.analysis_data`, by id), the
  study's datasets it names (`adsl`), and `ard` when the report has
  analyses
  ([`tfl_run_output()`](https://ichirio.github.io/tflspec/reference/tfl_run_output.md)
  gives them so). A sample dataset of tflspec's it names and is not
  given stops (class `tfl_content_data`): never the sample data.

- study:

  For content objects whose `from:` names a study dataset
  (`from: adae`): the study, whose `spec/data.yml` says where it is
  (read from the working directory, the study folder). For a figure with
  an analysis set (its data's `population:`) that reads a dataset: the
  study
  ([`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md))
  or its folder. The set's subjects are made as the report's program
  makes them (its data part, from the study's files) and every dataset
  the figure reads is joined to them. Such a figure given no study, or a
  set the study does not define, is an error: never a figure of every
  subject.

## Value

For a table, the
[`rtfreporter::table_plan()`](https://ichirio.github.io/rtfreporter/reference/table_plan.html);
for a figure, the ggplot; for a report that places several objects
(`page: layout:`), the objects its content makes, a named list.

## Details

A table's or listing's content that makes named objects (object cards,
`- {name, from, calls}`) makes each in order, as its program writes
them: an object the page places with the table's own rules, the others
as their statements. With `page: layout:` it gives every object by name
(the layout's are checked: each made, each a table) – what
[`tfl_report()`](https://ichirio.github.io/tflspec/reference/tfl_report.md)
takes; with none, the last object, the plan. So does a report's own code
that leaves a named list, with a layout (see
[`tfl_read_output()`](https://ichirio.github.io/tflspec/reference/tfl_read_output.md),
"Several objects in one report").

## See also

[`tfl_content_code()`](https://ichirio.github.io/tflspec/reference/tfl_content_code.md)

## Examples

``` r
if (requireNamespace("cards", quietly = TRUE)) {
  ard <- cards::ard_stack(cards::ADSL, .by = ARM,
                          cards::ard_tabulate(variables = SEX))
  out <- tfl_output("T-1", "table", template = NULL, content = list(
    tfl_item("normalize_ard", list()),
    tfl_item("table_plan", list(cols = "ARM", rows = list(group = "variable"))),
    tfl_item("plan_cells", list(categorical = "{n} ({p:.1f%})"))))
  p <- tfl_content_run(out, ard)
  class(p)
}
#> [1] "table_plan"
```
