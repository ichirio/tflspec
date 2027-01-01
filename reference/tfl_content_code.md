# The code of a report's content, from its spec file

Writes the program a report's `content:` stands for – for a table, the
`table_plan()` pipeline: one line an item, in the items' order, with
their arguments as R takes them (`!r` as code, `{fn:, args:}` as the
call it names, maps and sequences as the vectors and lists each argument
takes;
[`tfl_schema()`](https://ichirio.github.io/tflspec/reference/tfl_schema.md)).
An item the report takes from the study's copy of its series (the
`standard_<kind>.yml` cards) or from another definition on its
template's chain says so in a comment above it. The output is the report
folded on its template's chain
([`tfl_resolve_output()`](https://ichirio.github.io/tflspec/reference/tfl_resolve_output.md)),
so no `!unset` is left.

## Usage

``` r
tfl_content_code(
  output,
  data = NULL,
  plan = "plan",
  pipe = NULL,
  template = c("call", "items"),
  study = NULL
)
```

## Arguments

- output:

  A report
  ([`tfl_output()`](https://ichirio.github.io/tflspec/reference/tfl_r.md)),
  resolved.

- data:

  The name of the object the pipe starts from; `NULL`: the output's
  `data$object`, else `ard` when the content normalizes it (a
  `normalize_ard()` item), else `data`. A table with `data.steps` (its
  Rework, the old process_code: optional R after `normalize_ard()` and
  before `table_plan()`) starts with `data <- ard |> normalize_ard(...)`
  (the content's own item with its arguments; `data <- ard` when it has
  none; `ard` is the output's object), then the steps as they are
  written, which start from `data` and leave `data`, and the pipe starts
  from `data`. Steps that never name `data` are an error. A table of
  records (`source: dataset`) and the report's own data code
  (`source: code`) have their steps alone, as they are written.

- plan:

  The name the plan is assigned to.

- pipe:

  `"|>"`, `"%>%"` or `"rstudio"` (RStudio's Insert Pipe Operator);
  `NULL` follows `getOption("rtfreporter.ard_pipe")`, else `"|>"`.

- template:

  `"call"` (default) or `"items"`. A figure of a series template
  (`<series>/<template>`, resolved by
  [`tfl_template_resolve()`](https://ichirio.github.io/tflspec/reference/tfl_template_resolve.md))
  whose content is a content function's card (`km_curves`, `forest_hr`):
  `content <- km_curves(km_fit = km_fit, ard = ard, params = list(...))`
  (the study's `fig_setup.R` defines it, so the program runs without
  tflspec) – the template's function, with the report's resolved
  arguments, one a line (the model `km_fit` written before it);
  `"items"` writes its design.

- study:

  The study
  ([`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md))
  or its folder; for a listing of records (`data: {source: dataset}`)
  the code starts with its data part, as
  [`tfl_listing_code()`](https://ichirio.github.io/tflspec/reference/tfl_listing_code.md)
  `part = "data"` writes it (the dataset read, its condition, code lists
  and order). `NULL`: the content only. A figure with an analysis set
  (its data's `population:`) that reads a dataset starts with the set's
  subjects, made as the report's program makes them, and every dataset
  it reads is joined to them; with no study (or a set the study does not
  define) it starts with a [`stop()`](https://rdrr.io/r/base/stop.html)
  line saying so: never a figure of every subject.

## Value

The code, one element a line.

## Details

A table's `plan_levels()` that says what its ARD already says is left
out, here and in
[`tfl_content_run()`](https://ichirio.github.io/tflspec/reference/tfl_content_run.md):
a column's order that is the report's code list (applied when the ARD is
made, a factor cards keeps in its order), and the variables in the order
of the ARD's analyses. An order of the report's own, a column no
analysis reads, a column an analysis that is not cards' reads (cardx's
survfit names the arms from the strata) and a report whose data steps
make its data keep theirs.

A report whose content is its own code (`content: !r`, any kind: the
code leaves `content`) is that code, after the data's steps. A figure's
content is its layers (the code of the design the report stands for: its
`data` steps and statistics, the layers, its code lists): the figure in
`content`, not saved.

## See also

[`tfl_table_code()`](https://ichirio.github.io/tflspec/reference/tfl_table_code.md)
for a table workbook;
[`tfl_schema()`](https://ichirio.github.io/tflspec/reference/tfl_schema.md).

## Examples

``` r
out <- tfl_output("T-1", "table", template = NULL, content = list(
  tfl_item("table_plan", list(cols = "TRTA", rows = list(group = "variable"))),
  tfl_item("plan_cells", list(categorical = "{n} ({p:.1f%})")),
  tfl_item("plan_sort", list(keys = c("-n")), from = "defaults")))
cat(tfl_content_code(out), sep = "\n")
#> # BIGN: the column headings' N, apart from the table's rows
#> data <- bign_drop(data)
#> 
#> plan <- table_plan(data, cols = "TRTA", rows = c(group = "variable")) |>
#>   plan_cells(categorical = "{n} ({p:.1f%})") |>
#>   # (study default)
#>   plan_sort("-n")
```
