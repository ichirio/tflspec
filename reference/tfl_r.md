# R objects of the YAML spec

The values a spec may hold that are not plain data, and the pieces a
report is made of:

## Usage

``` r
tfl_r(code)

tfl_unset()

tfl_call(fn, args = list(), package = NULL)

tfl_item(fn, args = list(), from = "own", when = NULL)

tfl_output(
  id,
  kind = "table",
  label = NA_character_,
  common = NULL,
  data = NULL,
  codelists = list(),
  content = list(),
  page = list(),
  ard = NULL,
  template,
  population = NULL,
  tokens = list(),
  study = NULL,
  ...
)
```

## Arguments

- code:

  One string of R code.

- fn:

  A function's name (`plan_cells`,
  [`cards::ard_summary`](https://pharmaverse.github.io/cards/reference/ard_summary.html),
  `rtf_border`).

- args:

  The arguments, a named list.

- package:

  The package `fn` is in, when its name does not say.

- from:

  Where an item came from: `"own"`, `"defaults"`, `"pattern:<name>"`,
  `"style:<name>"`, `"template:<name>"`, `"force"` (the study's
  rounding, `spec/options.yml` `rounding:`).

- when:

  A template report's own card only: the card's `when:`, placed when the
  template's param holds. `"{x}"` or a named list of one
  (`list(x = value)`), as written;
  [`tfl_template_resolve()`](https://ichirio.github.io/tflspec/reference/tfl_template_resolve.md)
  checks it.

- id:

  The report's id (letters, digits, `.`, `_`, `-`); the file is
  `spec/outputs/<id>.yml`.

- kind:

  `"table"` (the default), `"listing"` or `"figure"`: a kind of
  tflspec's `spec/kinds.yml`.

- label:

  The report's label (`NA`: none).

- common:

  Removed: a report has no `common:`; its set is the data's
  ([`tfl_set_report_set()`](https://ichirio.github.io/tflspec/reference/tfl_set_report_set.md)),
  its set's label the report's `tokens = list(OUTPUT_POPULATION = )`.
  Given, it stops.

- data:

  What the report reads, its step 1: a list of definitions (`id`,
  `from`, `subjects_in`, `where` ..., one dataset each; in a YAML file
  the report's flat `data:` list) in the report's built data (a records
  table that still has the map: a list, `source = "dataset"` and
  `dataset`). A figure's data is its data rows only: its old map
  (`source = "code"` with `steps` ...) stops. A listing's records are a
  definition
  (`list(id = "adae_sub", from = "ADAE", population = "SAF", where = ..., arrange = ...)`):
  it prints the last one. Its old map (`source = "dataset"` with
  `dataset`, `population`, `where`, `sort` or `steps`) stops.

- codelists:

  The report's code lists, by variable: each a list of `{value, label}`
  entries, or a reference to one of the study's lists,
  `list(list = "SEX")` or `list(list = "SEX", codes = list("M", "F"))`
  ([`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md)).

- content:

  The layers, a list of `tfl_item`.

- page:

  The document: `titles`, `footnotes`, `header`, `footer` (maps by
  line), `tokens`, and the `rtf_*` calls' arguments.

- ard:

  The report's part of the study ARD, made in the ARD stage before any
  report (a list: `analyses`, and `analysis_data` for a figure); `NULL`
  none. A table's or listing's definitions are `data:` in a file.

- template:

  The report's template, required: `list(name = , <argument> = ...)`,
  its name a series' definition (`"tflspec_v1/t_summary"`,
  `<series>/<name>`: a layout or a style; several definitions of one
  series as a vector, a page style and a look:
  `c("tflspec_v1/page_standard", "tflspec_v1/style_table")`) or another
  template's, its arguments beside the name (or as `args = list(...)`).
  The report is the template's chain folded with the report's own
  `data`, `analysis`, `content` and `page` over it
  ([`tfl_resolve_output()`](https://ichirio.github.io/tflspec/reference/tfl_resolve_output.md),
  [`tfl_template_to_spec()`](https://ichirio.github.io/tflspec/reference/tfl_template_to_spec.md)).
  `NULL`: none, a report built in R that is not resolved against a
  study. A report's old `extends =` and `style =` stop: its template
  names its style. The template's source dataset (its argument that
  picks one of the study's datasets, `from`) is written with its default
  when not given, so the report says which dataset it reads.

- population:

  Removed: the set is the data's
  ([`tfl_set_report_set()`](https://ichirio.github.io/tflspec/reference/tfl_set_report_set.md)).

- tokens:

  A named list of text (`list(OUTPUT_SECTION = "Demographics")`): the
  report's own tokens, written as its top-level `tokens:`.

- study:

  The study the report is for, whose copy of the template gives that
  default: a
  [`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md)
  or the study folder; `NULL`: the series folders
  ([`tfl_series_dir()`](https://ichirio.github.io/tflspec/reference/tfl_series_dir.md)).

- ...:

  Nothing is read here: an old report key (`extends`, `style`,
  `settings`, `layers`, `last_step` ...) stops with its old-form line,
  any other name stops "no argument".

## Value

`tfl_r()`: a string of class `tfl_r`; `tfl_unset()`: an object of class
`tfl_unset`; the rest: lists of class `tfl_call`, `tfl_item`,
`tfl_output`.

## Details

- `tfl_r()`: a string of R code, written as the `!r` tag
  (`where: !r "p > 0.5"`); kept as it is and put into the program
  unquoted. A condition in a language-neutral subset (column names,
  numbers, strings, `== != < <= > >=`, `& | !`, `%in% c(...)`,
  [`is.na()`](https://rdrr.io/r/base/NA.html), parentheses) is written,
  and read, without the tag in a slot that takes only R
  (`plan_filter(where)`): a Python reader can parse it without R. `!r`
  stays for the rest of R (`between()`), and is still read everywhere.

- `tfl_unset()`: the `!unset` tag – a value a report sets to nothing,
  overriding its defaults (writing nothing leaves the default). It is
  resolved when the defaults are layered; the generators never see one.

- `tfl_call()`: a nested call (`{fn: rtf_border, args: {top: single}}`),
  for an argument that is itself a constructor's result.

- `tfl_item()`: one layer of `content:` – a function (`fn`), its
  arguments by name (`args`), and where it came from (`from`: `"own"`,
  `"defaults"` or `"pattern:<name>"`).

- `tfl_output()`: one report: `id`, `kind`, `label`, `data`,
  `codelists`, `content` (a list of `tfl_item`) and `page`.

## Examples

``` r
it <- tfl_item("plan_cells", list(continuous = list(n = "{N}")))
out <- tfl_output("T-1", "table", content = list(it),
                  template = list(name = c("tflspec_v1/page_standard", "tflspec_v1/style_table")))
out$content[[1]]$fn
#> [1] "plan_cells"
```
