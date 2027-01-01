# A report's template with its values filled in

Reads the report's template (`template: name: <series>/<template>`),
puts the report's arguments (directly under `template:`, next to
`name:`; `template: args:` and step sections holding arguments are old
forms and stop) over the template's defaults, resolves the series' and
the study's values (`!series`, `!study`, `!fixed`), fills in the
`"{name}"` spots of the template's `data:` rows, analysis items, content
and page, and merges the report's own `data:` rows into the template's
by id, key by key – but a report row's `where:` is added to the
template's conditions (both hold) and its `then:` runs before the
template's step (`!unset` takes the template's away); a report row with
`code:` makes the whole data, and replaces the template's row of its id.
The result is a plain report SPEC, as
[`tfl_read_output()`](https://ichirio.github.io/tflspec/reference/tfl_read_output.md)
reads one.

## Usage

``` r
tfl_template_resolve(report, template = NULL, study = NULL)
```

## Arguments

- report:

  A report SPEC (a list, as read) or its file.

- template:

  A template, `"<series>/<template>"`; default the report's
  `template: name:`.

- study:

  The study: the study folder, its `study.yml` file, or `study.yml` read
  as a list (`settings:`; with attribute `"study_dir"`, the study
  folder, it reads that study's copies); `NULL` for none.

## Value

A `tfl_output` (the report as a report SPEC). Its attribute `"args"`
holds the template's arguments as used, and `"origins"` where each came
from (`"report"`, `"template"`, `"series"` – a `!series` value, from the
study's copy of `series.yml` –, `"study"` – a `!study` value, from
`study.yml`, or its fallback's origin –, `"fixed"`). Its attribute
`"from"` holds `page`: for each page key, band, block and line, the
definition of the chain that last set it, or `"report"` (a named
character vector: `"rtf_page"`, `"rtf_page.margin_top_in"`, `"header"`,
`"header.first"`, `"header.first.1"`, `"footer.1"` ...).

## Details

The template's `page:` holds the page's defaults; the report's `page:`
changes only what it writes: a call's arguments (`rtf_page`, ...) and
`tokens` name by name, a band's lines by number (and the blocks `first`
and `last`), a line's cells one by one. An unnamed sequence of lines
replaces the band's numbered lines. `!unset` stays in the page, to drop
that cell, line, block or band when the page is resolved over the page
settings
([`tfl_resolve_output()`](https://ichirio.github.io/tflspec/reference/tfl_resolve_output.md));
[`tfl_page_origins()`](https://ichirio.github.io/tflspec/reference/tfl_page_origins.md)
says which layer gave each field.

A report's value replaces the default, but for an argument of a map type
whose default is the series' (`!series K`, such as `formats`): the
report's map is put over the series' map name by name. A name the report
writes replaces the series' value of that name (a map value merges into
the series' map of that name, in the same way), a name whose value is
`!unset` is removed, and the names the report does not write keep the
series' values.

An argument the report writes `~` (YAML null) is not given: the default
applies, as when it is left out. None (the argument not passed) is
`!unset`; `NULL` itself is `!r NULL`. A list argument (`list<...>`) the
report gives is never empty, has no `""` or `NA` entry, and is not a map
where a sequence is declared: such a value stops, naming the argument.

An analysis item's `analyses:` (`per`, `ids`) says its analyses:
`per: variable` one a variable (its id the variable's entry in `ids`,
else the variable's name); `per: level` or `per: [columns]` one row
whose `analysis_per` tells the generator how to name the analyses; no
`per` one analysis, the item's id. `per: level` with an `id_prefix` (may
be empty) names the depths `<prefix>_ANY`, `<prefix>_L1`, ... (no
prefix: `ANY`, `L1`, ...), each replaced by its entry in `ids`.
`per: [columns]` makes an analysis a value of the columns (joined by
`_`: `ALT`, `ALT_HIGH`), on an item with condition rows or without (each
call's rows by their own value); its `ids` give some values an id of
their own (`{ALT: ALT_SHIFT}`). An item's `conditions:` is a data frame,
one row a run, its columns the item's `params` (and `analysis_id`, a
row's own id, when a row gives one): the template's rows first, then the
report's (`"{conditions}"`).

A template's `derive:` map gives names of its own, each one operation on
the arguments' values, worked out in the order written once the
arguments are known; the template's `data:`, `analysis:`, `content:`,
`page:` and later `derive:` entries use them as `"{name}"`, as an
argument. A derived name is not an argument: it has no card, is not in
the result's `"args"`, a report cannot give it and it cannot be a
param's name. The operations (one a name; another key stops):

- `value: x`:

  `x` as it is filled in.

- `if: x, then: a, else: b`:

  `a` when `x` is something (not nothing, `FALSE`, `""` or empty), else
  `b` (default nothing). With `is: v`, when `x` is the value `v`; with
  `has: v`, when the list `x` holds the value `v` (text, after
  [`as.character()`](https://rdrr.io/r/base/character.html); `v` is
  filled in, as `{name}`). An `if:` takes `is:` or `has:`, not both.

- `last: x`:

  the last element of the list `x`.

- `but_last: x`:

  all but the last (nothing for fewer than two).

- `join: x, sep: s`:

  the elements as one text, `s` between them (default `", "`).

- `keys: x, prefix: p`:

  a map `p1: x1, p2: x2, ...`.

- `each: x, to: t`:

  a list, `t` filled in once an element of `x`: a row of a table (a map)
  gives its columns as names inside `t` (a column the row leaves out is
  nothing), any other element is `"{item}"`. A row's column (or `item`)
  named as an argument or a derived name stops: a name inside `t` means
  one thing.

- `pairs: x, key: k, value: v`:

  a map from the table `x` (a list of rows): each row's column `k` the
  name, its column `v` the value, in the rows' order. A row without `k`
  gives nothing; one without `v` gives nothing for its name. A name
  twice stops. With `indent: i`, the value is a text and the row's
  column `i` how many levels it is indented (a whole number; left out,
  0): four non-breaking spaces a level, as rtfreporter's `plan_stub()`.

- `given: [name, ...]`:

  `TRUE` when the report itself set any of these arguments (a default, a
  series' or a study's value does not count, nor one the report writes
  out at the template's default), else nothing. A name that is not a
  param of the template stops.

- `tokens: x`:

  the names of the `{name}` (or `{name:format}`) spots in the texts of
  `x`, a cell template or a map of them, in order, once each: the
  statistics a table's cells show.

- `unique: x`:

  the elements of the list `x` once each, in order
  (`unique: ["{a}", "{b}"]`: those of `a`, then those of `b` not in
  `a`).

- `wrap: x, width: n`:

  the text `x` with line breaks, at the spaces between words, so that a
  line is no longer than `n` characters; a `width` that is nothing or
  `!unset`: `x` as it is.

- `pick: x, from: m, else: d`:

  for each name in the list `x`, its text in the map `m`, else in the
  map `d`, else the name itself. One plain text in place of a map holds
  for every name.

- `label: x`:

  the label of the variable named `x`: the study's code list `variable`
  (its codes the variables' names), else the name itself.

- `header: x, auto: a, fit_keys: k, fit_must: m`:

  a table's column header: the cells `x` (the report's `col_header`,
  else the template's default) when they have a line or a cell for every
  column variable `k` and column `m`, else the automatic cells `a`; a
  header the report itself writes is used as it is (its misfit stops,
  the check of `col_header`).

- `codelabel: x, of: v, rows: r`:

  the labels of the codes `x` in the code list of the variable `v` (the
  report's, else the study's) (a code with no label is its own);
  `rows: true`: a row `item` (the code), `item_label` each, for `each:`.

- `codelist: x, without: w`:

  the values of the code list of the variable `x` (the report's, else
  the study's), in its order, without those of `w`; nothing when neither
  has a code list of `x`.

- `percent: x`:

  the number `x` as percent, without the sign: `"95"` for 0.95 (a
  confidence level in a title).

Each gives nothing for an empty `x`. A value that is nothing drops its
key, its list element, and an item whose map is left empty; so a content
item written `plan_total: "{total_args}"` with
`total_args: {if: "{total}", then: {position: last}}` is left out when
`total` is off.

A template's content card, data row or analysis row, and a report's own
content card, may carry `when:`, a key of the item (a card is its one
function key with `when:` beside it, a named plot's own cards too), in
two forms and no R: `when: "{x}"` places the item when the param `x` is
true (`x` must be a logical param), and `when: {x: value}` when `x`
equals the value (text, after
[`as.character()`](https://rdrr.io/r/base/character.html); a list of
values: one of them; a list param never equals). `x` is a param of the
template or a name of its `derive:` (`"{x}"` places the item when its
value is `TRUE`). Any other form stops, naming the template or report
and the item. It is read once the params and `derive:` are set, before
the rows and cards are filled in, and taken off the items placed. An
item whose condition fails is not placed; the result's attribute
`"not_placed"` lists them, a data frame with `kind` (`"card"`, `"data"`,
`"analysis"`), `layer` (`"template"` for the template's own lists,
`"report"` for the report's own cards), `id` (the row's, or `NA`),
`position` (its place in the list it came from), `fn` (a card's
function, or `NA`), `reason` (`"risktable is false"`, for the console),
and the condition as data, for a screen that words it in its own
language: `param` (the param's name), `expect` (a list column: `TRUE`
for the first form, the value or values for the second) and `value` (a
list column: the param's value). The attribute `"conditions"` is the
same for every item that carried a `when:`, placed or not, in the order
read, with a last column `placed` (logical); a placed item's `reason` is
the positive sentence (`"flag is true"`, `"mode is b"`,
`"mode is one of b, c"`), so a card can show its condition.
`"not_placed"` is its rows with `placed` `FALSE`, without that column.
For example `when: {conf_band: [pointwise, hall_wellner]}` places a card
when `conf_band` is either. A value that is only there to make a card or
row empty is a `when:`; `derive:` stays for values it works out.

A template's `check:` list states rules between its arguments. Each item
has two keys: `fail:` (one `derive:` operation, as above) and `message:`
(text, `"{name}"` filled in). The items are worked out in order once
`derive:` is; when an item's `fail` is something (the `if:` rule),
resolving stops with `<template>: <message>`. An item may also list
`args:`, the params the rule asks for (one of them is enough): when all
of them are empty, it stops with the error of a required argument left
empty (class `tflspec_template_args_missing`, the one a screen shows as
a note). With one of them filled in, or with no `args:`, it stops with
the message (class `tflspec_template_refused`: its `args`, and as `text`
the message alone, for a screen that shows it at the arguments). An item
may list `marks:` too, the fields a screen marks when the rule stops:
the one to change first, the missing or conflicting one after it. It
does not change the check; the refused error's `args` are the `marks:`,
else the rule's `args:`. A name in `marks:` that is no param of the
template stops as `args:` does. An unknown key, a missing `fail` or
`message`, or a `check:` that is not a list stops too. An operation
inside `then`/`else` is not worked out: derive a name for it and write
`"{name}"`.

A study reads its own copy of the series and the template
(`<study>/spec/series/<series>/`, `tflplanner::tfl_copy_templates()`)
and nothing else: a template it has not copied stops, with the call that
copies it. Only a study given without its folder (`study.yml` read as a
list, or `NULL`) reads the source folders
([`tfl_series_dir()`](https://ichirio.github.io/tflspec/reference/tfl_series_dir.md)).
A `study.yml` with `series_settings:` stops: a study's series values are
in its copy of `series.yml` (`tflplanner::tfl_series_values_set()`).

## See also

[`tfl_arg_defs()`](https://ichirio.github.io/tflspec/reference/tfl_arg_defs.md),
`tflplanner::tfl_copy_templates()`,
[`tfl_series_dir()`](https://ichirio.github.io/tflspec/reference/tfl_series_dir.md)

## Examples

``` r
report <- list(
  id = "T-14-1-1", kind = "table",
  template = list(name = "tflspec_v1/t_dm_baseline",
                  continuous = "AGE", categorical = c("SEX", "RACE")))
out <- tfl_template_resolve(report)
# the arguments used, and where each came from
attr(out, "args")[c("population", "by", "continuous")]
#> $population
#> [1] "SAF"
#> 
#> $by
#> [1] "TRT01A"
#> 
#> $continuous
#> [1] "AGE"
#> 
attr(out, "origins")[c("population", "by", "continuous")]
#> population         by continuous 
#>   "series" "template"   "report" 
```
