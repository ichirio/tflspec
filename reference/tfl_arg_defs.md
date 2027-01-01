# The definitions of the arguments a card takes

One definition of every argument, for the function cards and the
templates' cards alike: the screen (tflplanner) and the AI kit read this
table only. A function card calls a function of the function dictionary
(`inst/spec/schema.yml`) or one of its two row cards (`"data"`,
`"analysis"`); a template is one large card made from its `params:`.

## Usage

``` r
tfl_arg_defs(fn = NULL, template = NULL, study_dir = NULL)
```

## Arguments

- fn:

  A function of the schema (`"plan_cells"`), or `"data"` (the keys of a
  `data:` row) or `"analysis"` (the keys of an analysis item). A schema
  function in the card table `inst/spec/arg_tiers.csv` (`fn`, `arg`,
  `tier`) takes its arguments' `tier` from it: the arguments it lists
  are the function's `key` ones (in place of its `visible:` list and
  `main: true`), the rest folded; a `tier:` written in schema.yml wins.

- template:

  A template, `"<series>/<template>"` (`"tflspec_v1/t_summary"`). Its
  file is found in the series folders: the option `tflspec.series_dir`
  (tflplanner sets it to its home's `standards/series/`), the company
  packages' (the option `tflspec.series_packages`), the series tflspec
  ships.

- study_dir:

  A study folder: the template is read from the study's copy
  (`tflplanner::tfl_copy_templates()`) instead, a template of the
  study's own (copied with `as`) too. `NULL` (default) for the series
  folders.

## Value

A data frame, one row an argument in the definition's order (the card's
order); a schema function with `...` (its `dots:`) has a last row `...`,
of the dots' type. Its attribute `"groups"` is the card's groups in
their order, a data frame `id`, `label_en`, `label_ja` from the
function's `groups:` list or, for a template, its series' `series.yml`
(a template's own `groups:` replaces it), entries
`{id: , label: {en: , ja: }}`; no rows when none is written (one unnamed
group). For `fn`, its attribute `"fn"` is the function's one-row data
frame of
[`tfl_fn_defs()`](https://ichirio.github.io/tflspec/reference/tfl_fn_defs.md)
(its join, the argument the pipe fills, what it gives; `"data"` is the
`data_row` row), `NULL` when it has none. The columns:

- name:

  the argument.

- label_en, label_ja:

  its label, from `label: {en: , ja: }`; a plain `label:` is English
  (`label_ja` `NA`); `NA` when there is none.

- help_en, help_ja:

  its help, from `help: {en: , ja: }` or a plain `help:` (English), else
  the description.

- step:

  `data`, `analysis`, `content` or `page`: the card's part.

- group:

  the id of its group (one of the attribute `"groups"`), from `group:`;
  groups divide a step. `NA`: the unnamed group.

- input:

  `pick`, `text`, `condition`, `table` or `r` (an R expression, the one
  form whose field can be written in R; the default for a type `r`,
  `formula` or `guard`, `condition` for a `where`).

- type:

  the data type, in the schema's notation: `logical`, `number`,
  `string`, `r`, `column`, `level`, `list<...>` (several), `enum[a|b]`,
  `map<...>`, `vec<...>`, `rows<...>` (a table), `template`, and their
  unions with `|`.

- required:

  `TRUE` for an argument that has no default and must be given.

- default:

  (a list column) the default as written; a tagged value (`!series K`,
  `!study K`, `!study {key: K, fallback: V}`, `!fixed v`, `!r`) is a
  `tfl_tagged` object. It is resolved for a study by
  [`tfl_template_resolve()`](https://ichirio.github.io/tflspec/reference/tfl_template_resolve.md).
  A schema function's argument with no default written takes the
  function's own default when that is one `TRUE` or `FALSE` and the
  argument's type is a logical kind; any other formal default gives
  none.

- default_kind:

  `value`, `study`, `series`, `unset` or `fixed`; `NA` when there is no
  default.

- unset:

  what "(none)" (`!unset`) does, from `unset:` (the words of a template
  parameter): `omit` (the argument is left out), `step_off` (its step is
  not made) or `stop` (it needs a value: "(none)" is not offered); by
  default `stop` for a required argument, else `omit`.

- choices:

  (a list column) the sources of the choices, in order: the closed words
  of
  [`tfl_choice_sources()`](https://ichirio.github.io/tflspec/reference/tfl_choice_sources.md)
  (14: `vars(<data>)`, `levels(<var>)`, `codelist(<name>)`,
  `columns(<object>)`, `populations`, `study_data`, `objects(<kind>)`,
  `stats`, `format_sets`, `styles`, `figure_style(<palette|marker>)`,
  `tokens`, `fixed`, `from_args(<arg>, ...)`). Another word stops; an
  old word (`report_data`, `ard`, `study_info`) stops naming the new
  one, and so does `levels(<arg>)` of an argument of the card (write
  `levels(from_args(<arg>))`).

- values:

  (a list column) the fixed values (`fixed`, an `enum`). `values:`
  writes each as a value or `{value: , label: {en: , ja: }}`.

- value_labels:

  (a list column) the values' labels, a data frame `value`, `label_en`,
  `label_ja` (from the values' `label:` or the argument's `labels:` map,
  value: label); `NULL` when none has one.

- free:

  a pick that also takes a value not in the list.

- ordered:

  a pick of several whose order matters.

- columns:

  (a list column) a table's columns, defined the same way; `"params"`
  for a template's conditions table (its columns are the item's
  `params:`); in a list, an unnamed `"params"` marks where the item's
  params go (an item's conditions: `"params"`, `where`, an optional
  `analysis_id`). A named column's definition also has `label_en`,
  `label_ja`, `help_en`, `help_ja`, from its own `label:` / `help:` or
  the argument's `labels:` map (column: label). A `map<K, V>`'s two
  columns are written `columns: {key: {label: }, value: {label: }}`; a
  value that is itself a map has its own `columns:` (the same form).

- new_row:

  (a list column) a table's values for a row the user adds, by column
  (`new_row: {key: subgroup}`); `NULL` when none. Each name must be one
  of the argument's `columns:`.

- fixed_rows:

  (a list column) a template's table param: the rows the template writes
  with fixed values next to its `"{name}"` (the ALL row of forest_hr's
  conditions), a data frame whose attribute `"position"` gives each
  row's place, `"before"` or `"after"` the report's rows; `NULL`
  otherwise.

- tier:

  the display attribute: `required` (must be given), `key` (shown even
  at its default), `usual` or `other` (both shown folded). A schema
  function's argument in its `visible:` list or marked `main: true` is
  `key`.

- passes_to:

  (a list column) where the value goes, as written in `passes_to:`:
  `"<fn>.<arg>"` or `"<fn>.<arg>.<name>"`, the study keys' grammar, one
  or several; empty for none.

- member_of:

  the list argument it is a member of (written `member_of:`, after its
  parent); `NA` otherwise.

- role:

  the argument's role (`role:`, one argument a card at most):
  `"population"`, a template's analysis set; `"source"`, a data row's
  source dataset (`fn = "data"`: `from`); `"group"`, a template's
  groups' variable (the treatment); `"records"`, a template's records'
  dataset when it picks two datasets (the other is the subjects'); `NA`
  otherwise. A role param's pick takes only the listed values (`free` is
  `FALSE`).

- rows:

  (`fn = "data"` only) the kind of data row the key is for: `"subject"`
  (a row with `population`), `"records"` (a row with `subjects_in`) or
  `"all"`.

- sample:

  (a list column) a template argument's sample value (`sample:`): a
  typical value to edit for each study, which
  [`tfl_report_params()`](https://ichirio.github.io/tflspec/reference/tfl_report_params.md)
  writes in a new report; it is no default and is never used in
  resolving. `NULL` when none. An argument with a `default:` value takes
  none.

- min,max:

  (numeric columns) the range a number or integer argument takes, both
  ends inside (`min:`, `max:`); `NA` for an end not written.

- instead_of:

  (a list column) the arguments this one takes the place of
  (`instead_of:`): a report gives this one or those. Empty for none.

- only_with:

  (a list column) the arguments this one needs (`only_with:`;
  `by_heading`: `by`): a report that gives this one gives those too.
  Empty for none.

- placeholders:

  (a list column) a text's placeholders (`placeholders:`): the names of
  the placeholders it takes for each column's own value (`col`: `{col}`,
  `{col1}` ...). A text with none of them prints the same over every
  column. Empty for none.

- description:

  one line.

- editor:

  the tflplanner special editor the definition names, from `editor:`:
  one of `roles`, `cells`, `header_lines`, `digits`, `levels`,
  `sort_keys` (the closed list kept here); `NA` when none (the planner
  draws the field from `input` and `type`). A row with an editor still
  has its `input`, the value form for the CUI and the AI kit. A schema
  function's `dots:` may write it too (the `...` row).

- dots_style:

  the `...` row only: `named` (the item's other keys are the entries, by
  name) or `positional` (the entries are the value of the one key
  `dots_key`), from the `dots:` entry's `style:`; `NA` on every other
  row.

- dots_key:

  the `...` row only: the key of positional dots (`plan_sort`: `keys`);
  `NA` for named dots and on other rows.

- dots_map:

  the `...` row only: `TRUE` when R code may also give the entries as
  one named vector (`plan_labels(c(AGE = "Age"))`); `NA` on other rows.

A definition stops, saying what to write, for an unknown `tier` or
`unset` or `editor` word, a `group` not in `groups:`, a `member_of` that
is not another argument, a malformed `passes_to`, a label or help that
is neither a text nor `{en: , ja: }`, and a choice word outside the 14.

## See also

[`tfl_schema()`](https://ichirio.github.io/tflspec/reference/tfl_schema.md)
(the schema's functions),
[`tfl_choice_sources()`](https://ichirio.github.io/tflspec/reference/tfl_choice_sources.md)
(the choice sources),
[`tfl_template_resolve()`](https://ichirio.github.io/tflspec/reference/tfl_template_resolve.md)
(a report's template with its values filled in, and where each came
from).

## Examples

``` r
d <- tfl_arg_defs(fn = "analysis")
d[, c("name", "input", "type", "tier")]
#>            name     input                           type     tier
#> 1            id      text                         string required
#> 2         label      text                         string    usual
#> 3          type      pick          enum[ard|model|value]    usual
#> 4        method      pick                         string required
#> 5          data      pick                         string required
#> 6        params      text                   list<string>    other
#> 7    conditions     table     rows<map<string,string|r>>    other
#> 8         where condition                              r      key
#> 9        derive     table                  map<column,r>    other
#> 10       levels     table        map<column,list<level>>    other
#> 11           by      pick                   list<column>      key
#> 12    variables      pick                   list<column>      key
#> 13   statistics      pick                   list<string>      key
#> 14  denominator      pick                         string      key
#> 15      overall      pick                        logical    usual
#> 16      formats     table      map<string,number|string>    usual
#> 17 analysis_ids     table             map<column,string>    other
#> 18         args         r                              r    other
#> 19         ards     table rows<map<string,list<column>>>    other
#> 20         post         r                              r    other
#> 21         code         r                              r    other
head(tfl_arg_defs(fn = "plan_cells")[, c("name", "input", "type")])
#>         name input
#> 1      stats  pick
#> 2      value  text
#> 3         na  text
#> 4      notes  pick
#> 5    default table
#> 6 continuous table
#>                                                                                       type
#> 1                                                                         enum[cells|rows]
#> 2                                                                                   string
#> 3                                                                                   string
#> 4                                                                                  logical
#> 5 template|map<string, template|list<guard|template>>|call<cell_rows>|list<guard|template>
#> 6 template|map<string, template|list<guard|template>>|call<cell_rows>|list<guard|template>
```
