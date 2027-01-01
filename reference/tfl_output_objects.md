# A report's named objects, and where each is used

Every object a report's program makes under a name, one row each in the
order the report defines them: its data rows (`data:`, the name is the
row's `id`), the objects sheet's objects, its analysis items (an ARD or
a value item's default name made from its `id`, a model item's `id` in
lower case), a figure's data steps that name what they make and its
named plots (`- km: [items]`), and the result of each stage (`ard`,
`plan` or `content`, `doc`). A written name is the R object's name (card
rule 7); a default name is made by the same code that writes the
program. For a screen that lists a report's objects, lets a person pick
one where a field names one, rename one
([`tfl_output_rename()`](https://ichirio.github.io/tflspec/reference/tfl_output_rename.md))
or delete one
([`tfl_output_object_uses()`](https://ichirio.github.io/tflspec/reference/tfl_output_object_uses.md)).

## Usage

``` r
tfl_output_objects(output, study = NULL)
```

## Arguments

- output:

  A report
  ([`tfl_read_output()`](https://ichirio.github.io/tflspec/reference/tfl_read_output.md)).

- study:

  The study
  ([`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md)),
  or `NULL`. With it the list also has the data the ARD program makes
  itself (an analysis set's subjects, an analysis's own condition), and
  a data's `used_by` the analyses that read it as the program does
  ([`tfl_ard_data_names()`](https://ichirio.github.io/tflspec/reference/tfl_ard_data_names.md)).

## Value

A data frame, one row an object: `output_id`; `object` (the object of a
report part: `NA`, one report is one template); `name` (`adsl_sub`,
`km`, an ARD item's default name, `ard`); `id` (an analysis item's id,
the ARS analysis id; else `NA`); `stage` (`data`, `analysis`, `content`,
`page`); `kind` (`data`, `object`, `ard`, `model`, `value`, `plot`, and
the stage results `ard`, `plan`, `content`, `doc`; an object made by
process calls has the `returns` of its last call
([`tfl_fn_defs()`](https://ichirio.github.io/tflspec/reference/tfl_fn_defs.md))
when that is known; a name read from a step written as R is `unknown`,
but the step's final object); `where` (the stage and the position:
`data[2]`, `analysis[1]`, `content[3]`, `data.steps[2]`); `name_source`
(`written`: the SPEC writes the name; `default`: the stage's default –
an analysis item's from its id, a stage's result; `spec`: an analysis
item's `name:`); `changeable` (`FALSE`: the report cannot rename it –
the template defines it, it is a stage's result, the program makes it, a
name read from a step written as R); `used` (something names it or reads
it; a stage's result and an ARD item count as used); `from` (what it is
made from: a dataset or a data above, an item's `data` or `from`, `NA`);
`used_by` (the items that name it or whose R reads it, `|` between
them). Its attribute `uses` is the uses, one row a use: `name` (the name
as written there), `stage`, `where`, `item` (the data row's or the
item's id, the content function), `arg` (the field), `how` (`ref`: a
field that names it; `r`: R code that reads it, found by
[`tfl_code_refs()`](https://ichirio.github.io/tflspec/reference/tfl_code_refs.md)).

## See also

[`tfl_output_rename()`](https://ichirio.github.io/tflspec/reference/tfl_output_rename.md),
[`tfl_output_object_uses()`](https://ichirio.github.io/tflspec/reference/tfl_output_object_uses.md),
[`tfl_default_name()`](https://ichirio.github.io/tflspec/reference/tfl_default_name.md),
[`tfl_code_refs()`](https://ichirio.github.io/tflspec/reference/tfl_code_refs.md)

## Examples

``` r
out <- tfl_output("F-1", "figure", template = NULL, content = list(
  tfl_plot("km", list(tfl_item("ggsurvfit", list(x = "fit")))),
  tfl_plot("risk", list(tfl_item("tfl_risk_panel", list(fit = "fit")))),
  tfl_item("wrap_plots", list(plots = list("km", "risk"), ncol = 1))))
x <- tfl_output_objects(out)
x[, c("name", "stage", "kind", "where", "used")]
#>      name   stage    kind      where used
#> 1      km content    plot content[1] TRUE
#> 2    risk content    plot content[2] TRUE
#> 3 content content content    content TRUE
#> 4     doc    page     doc       page TRUE
attr(x, "uses")
#>   name   stage         where                item   arg how
#> 1  fit content content[1][1]        km$ggsurvfit     x ref
#> 2  fit content content[2][1] risk$tfl_risk_panel   fit ref
#> 3   km content    content[3]          wrap_plots plots ref
#> 4 risk content    content[3]          wrap_plots plots ref
```
