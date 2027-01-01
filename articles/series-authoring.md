# Writing a series

This article is for the person who writes a series of templates, or a
template in one, and for an AI agent that does the same work. It is the
one place that says how a series is built and how to write a template.
It covers any series: the `tflspec_v1` series that comes with tflspec,
and a series a company keeps under its own name.

The article follows the work in order. It starts with the folder, goes
on to one template file, its four steps and its params, and ends with
the checks and a checklist. For the use of a ready template, read
[Series base
templates](https://ichirio.github.io/tflspec/articles/series-templates.md).
For the SPEC rules that a template writes in (data lines, analysis
items, figures), read [Writing a
SPEC](https://ichirio.github.io/tflspec/articles/spec-rules.md), [The
table spec](https://ichirio.github.io/tflspec/articles/table-spec.md)
and [Figures](https://ichirio.github.io/tflspec/articles/figures.md).
The examples use `tflspec_v1` and the package’s fictional example data.

## 1. What a series is

A series is one folder of template files. The version is part of the
folder’s name (`tflspec_v1`). The series is **closed**: a template names
only definitions of its own series, and a name is never looked for in
another series.

A study does not read the series folder in the package. It reads its own
copy, in `spec/series/<series>/`:

- tflplanner’s `tflplanner::tfl_copy_templates()` makes the copy. A
  study made in tflplanner has it from the start.
- The study changes a template by editing the file in its copy. It
  changes a shared value in the copy’s `series.yml`
  (`tflplanner::tfl_series_values_set()`).
- When the series changes (a new tflspec), tflplanner’s
  `tflplanner::tfl_template_status()`, `tflplanner::tfl_template_diff()`
  and `tflplanner::tfl_recopy_templates()` list, show and copy the
  changes again.

A company series is a copy of `tflspec_v1` under a new name, then
changed. Rename the folder, `name:` and `package:` in its `series.yml`.
Then delete what the company does not need.

## 2. The folder

    tflspec_v1/
      series.yml
      options.yml  ard_methods.yml  ard_statistics.yml
      code_templates.yml  setup_code.yml
      templates/
        t_summary.yml  l_records.yml  f_km.yml  page_standard.yml  ...
      R/
        sample_dm_ard_rows.R  ...

`series.yml` is the common file of the series. Its keys:

| Key | What it holds |
|----|----|
| `name` | The series’ name; the same as the folder. |
| `label` | A short name for a screen. |
| `package` | The R package that the series’ own functions (`R/`) make (section 8). |
| `released` | The release date. |
| `needs` | The tflspec version the series needs. |
| `fixes` | The fixes of the series, as a list. |
| `values` | The values that templates share. A template reads one with `!series <key>`. |
| `descriptions` | One line for each key of `values:`. |
| `codelists` | The code lists of variables, such as `SEX` and `RACE`. |

A study’s own code list of the same name wins, whole. The other lists
come from the series.

The part files hold the series’ standards. tflspec has no standards of
its own, so each is read from the series’ folder, or from the study’s
copy:

- `options.yml`: the tokens (`COMPANY`, `STATUS`), the rounding and the
  options.
- `ard_methods.yml` and `ard_statistics.yml`: the analysis methods and
  the statistics.
- `code_templates.yml` and `setup_code.yml`: the code the generated
  programs are made from.

`templates/` holds the templates, one YAML file each. `R/` holds the
series’ own R functions (section 8). The `README.md` of
`inst/series/tflspec_v1/` lists the samples in `R/`.

## 3. A template file

Every file in `templates/` is a **definition**. A definition may write
`extends: <name>`, the name of one other definition of the same series.
The chain can be any depth. It is merged from the root down. There are
three roles:

- A **style definition** holds a page or a look, not both. A page style
  is `page_standard` or `page_small`. A look is `style_table` or
  `style_figure`. It has no processing.
- A **layout template** is a processing definition with its params. It
  extends a page style and a look side by side
  (`extends: [page_standard, style_table]`). `t_summary`, `l_records`
  and `f_km` are layout templates.
- A **report template** extends a layout template and gives defaults for
  its params and its data rows. It adds no processing.

Make a new layout template only when no existing layout can make the
output by changing its params. When a layout does it with other defaults
or other data rows, write a report template that extends it. Do not copy
the layout file. A report template looks like this (a table of the
related events by SOC and PT, from `t_hierarchy`; the file is an
example, not shipped):

``` yaml
name: ae_rel_soc_pt
label: Related TEAEs by SOC and PT
extends: t_hierarchy
params:
  from: {default: ADAE}
  where: {default: !r TRTEMFL == "Y" & AEREL == "RELATED"}
  any_row_label: {default: "Any related TEAE"}
```

A definition that extends a layout and also changes its processing (an
analysis row, a card, a param’s type) is a layout template that extends
another layout. `sample_dm_rows.yml` and `sample_shift_fn.yml` are two.
Use it only when the processing has to change.

A report names a template as `tflspec_v1/<name>`. The `name:` key of a
file is the same as the file’s name.

The top-level keys of a definition are a closed list. A key that is not
in it stops with a message. The list is the part “template” of
`R/spec_keys.R`:

| Key | Use |
|----|----|
| `name`, `label` | The name (the file’s name) and a short label. |
| `ai` | `ai: false` keeps a sample out of the AI’s choices. |
| `extends` | The definitions this one is merged over. |
| `params` | The arguments (section 5). |
| `groups` | How a screen groups the params. |
| `derive`, `check` | Values worked out from the params, and rules between them (section 5). |
| `data`, `analysis`, `content`, `page` | The four steps (section 4). |
| `figure`, `figure_style` | For a figure: the drawing’s name, and its size and look. |

A `"{param}"` in a step is replaced by the value of the param. This is
the shape of `t_summary.yml`:

``` yaml
name: t_summary
label: Summary
extends: [page_standard, style_table]
params:        # section 5
  ...
data:          # the steps, with "{param}" spots
  ...
analysis:
  ...
content:
  ...
page:
  titles: ~
  footnotes: ~
```

How the chain merges, in short:

- A scalar (`label`, `figure`): the later definition replaces.
- `params`: by name, key by key. `total: {default: true}` changes the
  default and keeps the type. `params: {x: !unset}` removes the param.
- `data`, `analysis`, `groups`: rows by `id:`. A row with the same id is
  rewritten key by key, but `where:` and `then:` are added: the row’s
  `where:` holds with the row above’s (both conditions), and its `then:`
  runs before the row above’s step (`!unset` takes the row above’s
  away). A new id is appended. `!unset {id: x}` removes the row. A row
  with `code:` replaces the row whole.
- `content`: a card with an `id:` replaces the card of that id above it.
  The other cards are appended.
- `page`: the arguments of each call, by name.
- `<key>: !unset` removes the key. `<key>: ~` is “not written”, and the
  value above stays.

The rules are the header comment of `R/tpl_chain.R`.

What a template fixes, and what it opens up as params, follows from what
the template is for. Anything that would make it a different table is
fixed. Everything else is a param with a default.

## 4. The four steps, by example

A layout template has up to four steps. Each step makes what the next
one reads.

| Step | It makes |
|----|----|
| `data` | The data rows the analysis reads: the population, the filters. |
| `analysis` | The ARD. A report has one ARD. |
| `content` | What rtfreporter places: a table plan, a listing, or a figure. |
| `page` | Only the placing: titles, footnotes, page breaks. No drawing size. |

### data

`data:` is a list of rows with an `id:`. This is the start of
`t_summary`:

``` yaml
data:
  - id: adsl_sub
    from: "{from}"
    population: "{population}"
    where: "{where}"
```

The row `adsl_sub` is the analysis set’s subjects. A row can also bring
variables from a line above (`join:`), give the order of a variable’s
values (`levels:`) and end in R (`then:`). Those keys are in [Writing a
SPEC](https://ichirio.github.io/tflspec/articles/spec-rules.md), section
1.

### analysis

`analysis:` is a list of items. Each has an `id:`, a `method:`, the
`data:` row it reads, and its variables. `t_summary` has three:

- `BIGN` counts the subjects of each column. It is the column
  headers’ N. Every layout template with an ARD has one.
- `CONT` is the continuous variables, one analysis a variable.
- `CAT` is the categorical variables. Its `denominator:` is the data row
  that the percentages divide by.

The denominator is written as two params. `col_header_n_data` (default
`adsl_sub`) is the row `BIGN` counts. `denominator` is the row the
percentages divide by; empty means the same row. A derived name,
`denominator_row`, holds the result, and every item that counts a
percentage writes `denominator: "{denominator_row}"`. The item that
makes a Total column has `overall: "{total}"`.

### content

For a table, `content:` is a table plan: a list of cards. Each card is a
`plan_*` function with its arguments. This is the start of `t_summary`’s
content:

``` yaml
content:
  - table_plan: {cols: "{by}", rows: {group: variable}}
  - plan_labels: "{labels}"
    id: labels
  - plan_cells:
      continuous: "{cells}"
      categorical: "{count_cell}"
    id: count_cells
  - plan_paginate_rows: {max_rows: "{max_rows}", split: group_safe}
    id: paginate
```

A listing (`l_records`) has `plan_listing` first, which names the
columns, then `plan_hide`, `plan_row_group`, `plan_empty` and
`plan_paginate_rows`. It has no `analysis` step.

A figure (`f_km`) has the drawing’s layers as cards: `ggsurvfit`, then
`add_confidence_interval`, `add_censor_mark`, `add_quantile` and
`scale_colour_tfl`. Its look (`theme_tfl()`) is the figure style’s. A
layer that comes and goes carries `when:` (section 5). The fit,
`km_fit`, is an `analysis` item of `type: model`, and the curves are its
object.

### page

`page:` places the objects and sets the titles, the footnotes and the
page breaks. The page and the header lines come from the page style that
the template extends (`page_standard`). The look of a table is in
`style_table`. The size of a figure is in `style_figure`’s
`figure_style:`, not in `page:`.

## 5. Params

Each param is an argument definition under `params:`. These two are from
`t_summary`:

``` yaml
params:
  population:
    type: string
    input: pick
    choices: populations
    required: true
    step: data
    tier: required
    description: The analysis set adsl_sub keeps (data.yml's populations).
  total:
    type: logical
    input: pick
    choices: fixed
    default: !series total
    step: analysis
    tier: usual
    description: A Total column from the overall rows.
```

The keys of a param:

| Key | Meaning |
|----|----|
| `type` | What the value is: `string`, `number`, `logical`, `column`, `list<column>`, `map<string,string>`, `enum[a\|b]`, `rows<...>` and so on. |
| `input` | How a screen asks for it: `pick`, `text`, `table` or `condition`. |
| `choices` | Where the choices come from (`populations`, `vars(adsl_sub)`, `objects(data)`, `stats`, `fixed`, `study_data` …). The words are a closed list, [`tfl_choice_sources()`](https://ichirio.github.io/tflspec/reference/tfl_choice_sources.md). |
| `default` | The template’s default. `default: ~` means “not given”. |
| `!series <key>` | A default read from `values:` of `series.yml`. Use it for a default that is the same in every report of the series. |
| `required` | `required: true`: the param has no default and a report must give it. |
| `unset` | What `!unset` on a report does to it: `stop` (a message), `omit` or `step_off` (the step it belongs to is left out). |
| `tier` | How a screen shows the param, one of two: shown on top (`required` or `key`) or folded (`usual` or `other`, which are treated the same). `required` also means a report must give a value; `key` is optional (a default, or none) but stays on top. The record filters `where` and `subject_where` are `key`. |
| `step` | `data`, `analysis`, `content` or `page`: which step uses the param. A report does not write it. |
| `sample` | A typical value to edit for each study, for a param with no `default:`. |
| `instead_of` | The params this one takes the place of. A report that gives both is an error. |
| `only_with` | The params this one needs. Given without them, it is an error. |
| `description` | One short sentence. |

[`tfl_arg_defs()`](https://ichirio.github.io/tflspec/reference/tfl_arg_defs.md)
lists the params of a template with these keys.

### derive, check and when

- `derive:` gives names to values worked out from the params, such as
  `denominator_row`. A derived name is not a param. A report cannot give
  it.
- `check:` stops with a message when params do not fit together. For
  example, `t_summary` needs `continuous` or `categorical`.
- `when:` on a data row, an analysis row or a card places it only for
  some values of the params.

The operations of `derive:` and the two forms of `when:` are in [Series
base
templates](https://ichirio.github.io/tflspec/articles/series-templates.md),
in the two sections “For template authors”.

### Rules for params

- Keep them few. A template has far fewer params than the functions it
  calls, because the template’s purpose fixes most of what those take.
- Do not make the rounding or the fonts a param. They come from the
  study’s setup and from the series’ look.
- Do not put a variable list in a default when the variables depend on
  the study’s data. Make it a required param. `t_summary` gives `by`,
  `continuous` and `categorical` no default for this reason.
- Write the denominator as the two params above.
- A param that no definition above types is an error in
  [`tfl_check_spec()`](https://ichirio.github.io/tflspec/reference/tfl_check_spec.md).
  A report template gives only `default:` for a param. It gives no
  `type:`.
- Always write the source datasets (`from`, and `subject_from`) in a
  report template, also when the layout’s default is the one meant. The
  definition then names the datasets it reads.
- A layout marks a param that has no default with `required: true`. To
  give it a default in a report template, write `required: false`,
  `tier: usual` and `unset: stop` with the `default:`.

## 6. Cards

A card is one item of `content:`: a `plan_*` function with its
arguments. Two things make cards easy to change.

- **`id:` on an item.** A definition that extends this one replaces the
  item that has the same `id:`. A card without an id can only be
  appended. So give an `id:` to each card that a report template or a
  company may want to change. `style_table` gives one to every card.
- **An appended card on a report.** A report’s own `content:` lists plan
  items that come after the template’s. A card of the same function as
  one in the template becomes one with it. The last one wins, and only
  the arguments the report writes change. This works for any plan item.
  The example is in [Series base
  templates](https://ichirio.github.io/tflspec/articles/series-templates.md),
  section “Example: an appended card”.

### Param or card

A param is for what most studies change. A card is for any one-off
change, and needs no param. Add a param only when many reports will set
it. When a change is rare, leave it to a card on the report.

### Where a change goes

Try these in order. Use the next one only when the one before cannot do
the change.

1.  **The order of values.** Use the factor levels of the data, a code
    list (`codelists:`), or the cards `plan_levels` (the order of a
    variable’s values) and `plan_sort` (the row order).
2.  **Totals, added rows, pages and filters.** Use a `plan_*` card.
3.  **dplyr lines** (`mutate()`,
    [`filter()`](https://rdrr.io/r/stats/filter.html)) in the data step
    (`then:`) or the analysis step. Use them only when no card does it.
4.  **A series R function** (section 8), part-sized. Use it only when
    neither a card nor a dplyr line works.
5.  **Reworking the steps.** This is the last resort.

The cards, by what you want:

| You want                                        | Card                  |
|-------------------------------------------------|-----------------------|
| The order and the subset of a variable’s values | `plan_levels`         |
| The row order, key by key                       | `plan_sort`           |
| A Total column or row                           | `plan_total`          |
| Another table’s rows under this one’s           | `plan_append`         |
| Only the rows that meet a condition             | `plan_filter`         |
| A column kept in the data but not printed       | `plan_hide`           |
| A row label or a value’s text                   | `plan_labels`         |
| A variable’s rows under one level of another    | `plan_nest`           |
| The text of the cells                           | `plan_cells`          |
| The decimals of the numbers                     | `plan_digits`         |
| The column header                               | `plan_col_header`     |
| Blank rows between groups                       | `plan_blanks`         |
| A sentence in place of an empty table           | `plan_empty`          |
| The most rows on a page                         | `plan_paginate_rows`  |
| A new page for each value of a column           | `plan_paginate_group` |

## 7. The three levels

A value reaches a report at three levels. Each one goes over the one
before it.

1.  **The series template.** The template’s defaults, and the shared
    values of `series.yml`. It is written once for all studies.
2.  **The study’s copy.** The study edits its copy of the template, or
    of a value in `series.yml`. This is the place for a study’s
    standard, such as its populations’ names or a template’s `max_rows`
    (the series has one value for each template, `max_rows_<template>`).
3.  **The report.** The report names the template under `template:` and
    writes the params it changes. It may append cards (section 6).

A report that uses a template has no `analysis:` section and no `args:`.
It writes flat values under `template:`.

## 8. R functions of a series

A series may bring R functions of its own, in `R/`. A function is one
file. Its roxygen has a `@section tflspec:` block with a YAML definition
(`label`, `description` and the `args` types). Names and defaults come
from the function’s formals, and help comes from `@param`. The file is
parsed, never run, to read the definition. Name the package in
`series.yml` (`package:`). A study’s `study_setup.R` loads the functions
from its copy’s `R/`.

A helper that a data row’s `then:` calls and that adds no column (it
checks, reorders or drops records) can say so, so that the review’s
check of the columns against the data still reads past it: write the
line `# adds-no-column:` and a few words in the comment right above its
definition (`name <- function(...)`), in a series’ `R/` file or in the
study helpers. Without the line the review cannot know what the helper
does to the columns, and leaves the analyses on that data out of the
check (no false error, nothing said).

### The rule

Write a series function by these rules:

- **One job.** It makes one thing: the ARD rows of one analysis, or one
  part of a plan.
- **One kind of return.** An analysis function returns ARD rows only. A
  content function returns what its card place needs.
- **No look.** It does no styling: no fonts, widths or borders. The look
  is the series’ style definitions.
- **Every value from params.** The function reads no fixed value that a
  report cannot change. The template passes each value as a `"{param}"`.
- **Never
  [`table_plan()`](https://ichirio.github.io/rtfreporter/reference/table_plan.html)
  or `plan_*` inside.** The plan is the template’s cards. A function
  that builds a plan hides it from a reader and from an editor.

### The example

`R/sample_dm_ard_rows.R` follows the rule. It is an analysis function:
it takes the subjects, the column variable and a definition table `defs`
(one row an analysis variable), and returns the ARD rows, each tagged
with the row’s `analysis_id`. It has no look. The labels and the formats
are the table’s, not read there. Its template, `sample_dm_rows`, calls
it as an analysis item:

``` yaml
analysis:
  - id: DM
    label: Demographics
    method: sample_dm_ard_rows
    data: adsl_sub
    by: ["{by}"]
    defs: "{dm_rows}"
    denominator: "{denominator_row}"
    missing: "{missing_row}"
    missing_text: "{missing_label}"
```

Every argument is a `"{param}"`. A function step is written like any
card or item, with the function’s name where a `method:` or a card goes.

### Three forms

A template can use a series function in three ways. `t_summary`’s own
processing is the first.

| Form | The function makes | A sample in `tflspec_v1` |
|----|----|----|
| Rows | the ARD rows (an analysis function, an own statistic) | `sample_dm_rows`, `sample_shift_fn` |
| Hybrid | one part of a figure, among cards | `sample_km_hybrid` (`sample_km_legend_theme()`) |
| Function | a whole figure; a sample paired with its card version | `f_km_fn` (card version `f_km`), `sample_km_fn` (`sample_km_plot()`) |

A table’s content is never built by a function.

Prefer cards. Write a template’s content with cards, and use a function
only for something complex that cards cannot do yet (section 6). The
program made from cards shows an R programmer what it does. A program
made from a function shows only its call. The function-built figures in
`tflspec_v1` are samples of this route. Their labels say so, and each
points to the card template of the same purpose, `f_km`. Use the card
template. `t_summary` and `t_shift` are the card versions of the two
analysis function samples.

## 9. A report that uses a template

A report names the template and writes only what differs. There are two
forms of a report, both made by
[`tfl_report_params()`](https://ichirio.github.io/tflspec/reference/tfl_report_params.md):

- **Minimal** writes the required params, the source datasets and what
  differs from the template’s defaults.
- **Full** (`tfl_report_params(sample = TRUE)` for a new report) writes
  every param with its value, to read and edit them in one place.

This is a minimal report:

``` yaml
id: T-14-1-1
kind: table
template:
  name: tflspec_v1/t_summary
  from: ADSL
  population: SAF
  by: [TRT01A]
  continuous: [AGE]
  categorical: [SEX]
```

The report’s values go over the template’s defaults. For a map such as
`formats`, the report’s names go over the series’ names one by one, and
`!unset` removes one. `~` means “not given”, and the value above stays.
[Series base
templates](https://ichirio.github.io/tflspec/articles/series-templates.md)
shows the two forms and every shipped template’s params.

## 10. Checking and running

Set up a small study the way the other articles do. This chunk writes
`study.yml`, `spec/data.yml` and `spec/options.yml`, copies the series
into the study, and defines the helper that resolves and runs a report:

``` r

library(tflspec)

study <- file.path(tempdir(), "authoring-study")
dir.create(file.path(study, "adam"), recursive = TRUE, showWarnings = FALSE)
sets <- c("adsl", "adae")
for (x in sets) {
  saveRDS(get(x), file.path(study, "adam", paste0(x, ".rds")))
}
outputs <- file.path(study, "spec", "outputs")
dir.create(outputs, recursive = TRUE, showWarnings = FALSE)
writeLines(c("spec_version: 3", "study_id: SERIES-2", "keys: {id: USUBJID}"),
           file.path(study, "study.yml"))
writeLines(c("datasets:", sprintf("  - {dataset: %s, level: ADaM, path: adam/%s.rds}", toupper(sets), sets),
             "populations:", "  - id: SAF", "    dataset: ADSL", "    where: !r SAFFL == \"Y\""),
           file.path(study, "spec", "data.yml"))
writeLines(c("rounding: sas", "tokens: {COMPANY: Example Pharma, STATUS: DRAFT}"),
           file.path(study, "spec", "options.yml"))

to <- file.path(study, "spec", "series")
dir.create(to, recursive = TRUE, showWarnings = FALSE)
invisible(file.copy(tfl_series_dir("tflspec_v1"), to, recursive = TRUE, overwrite = TRUE))

run_report <- function(file) {
  file.copy(file, file.path(outputs, basename(file)), overwrite = TRUE)
  st <- tfl_read_study_spec(study)
  out <- tfl_resolve_output(tfl_read_output(file.path(outputs, basename(file))), st)
  list(spec = out, study = st,
       ard_code = tfl_ard_code(st, output_id = out$id, save = FALSE, part = "body"),
       ard = suppressMessages(tfl_build_ard(st, dir = study, output_id = out$id, save = FALSE)),
       table_code = tfl_content_code(out, study = st))
}
```

A report, and its resolved code:

``` yaml
id: T-AU
kind: table
label: Demographic characteristics
template:
  name: tflspec_v1/t_summary
  from: ADSL
  population: SAF
  by: [TRT01A]
  continuous: [AGE]
  categorical: [SEX]
```

``` r

au <- run_report(file.path(tempdir(), "T-AU.yml"))
cat(utils::head(au$ard_code, 14), sep = "\n")
report_id <- "T-AU"

# ---- input data ----
adsl <- readRDS("adam/adsl.rds") |>
  blank_as_na() |>
  order_levels("SEX")

# ---- data ----
# adsl_sub: the subjects. population SAF
adsl_sub <- filter(adsl, SAFFL == "Y")

# ---- analyses ----
# BIGN: Subjects per group
.ard_bign <- adsl_sub |>
  mutate(across(where(is.character), ~ na_if(.x, ""))) |>
  ard_or_none(ard_tabulate, variables = TRT01A) |>
  fmt_ard(
    modifyList(
      fmt_default,
      list(
        N = 0L,
        mean = 2L,
        sd = 3L,
        median = 1L,
        min = 0L,
        max = 0L,
        p = label_round(1, scale = 100),
        `AGE:mean` = 1L,
        `AGE:sd` = 2L
      )
    )
  ) |>
  tag_ard(report_id, "BIGN", population = "SAF")

# AGE: Continuous
```

The functions to check a template by hand:

- [`tfl_template_resolve()`](https://ichirio.github.io/tflspec/reference/tfl_template_resolve.md)
  shows the code SPEC that a report becomes.
- `tfl_check_spec(study_dir)` checks the study’s SPEC.
  `tfl_check_spec(study_dir, output_id = "<id>", build = TRUE)` builds
  the ARD of one report.
- `tfl_run_output("<id>", dir = study_dir)` runs the report to its RTF.
- `tfl_series_read("<series>")` reads `series.yml`.

Look at the program and at the output. Compare the numbers with a count
made in plain R from the data. Do not take the expected numbers from the
template’s own output.

For `tflspec_v1` itself there are more checks, in
`dev/adding-a-template.md`: `test-series-files.R`,
`test-series-copies.R` and a test file of the template.

## 11. Checklist

- The file is `templates/<name>.yml`, with `name:` the same as the file
  name, and `extends:` a definition of the same series.
- Only the closed top-level keys are used.
- Every param of a layout has `type`, `input`, `step`, `tier` and
  `description`. A required param has no default.
- A report template gives a default with `required: false`,
  `tier: usual` and `unset: stop`, and no `type:`. It writes the source
  datasets.
- The denominator is two params: `col_header_n_data` and `denominator`.
- Few params. No rounding or fonts as a param. No variable list as a
  default.
- Each card a report or a company may change has an `id:`.
- A change goes in the order of section 6: cards first.
- A shared value is in `series.yml` under `values:`, and its line is
  under `descriptions:`.
- A series function follows the rule of section 8.
- The report resolves,
  [`tfl_check_spec()`](https://ichirio.github.io/tflspec/reference/tfl_check_spec.md)
  is clean, and the output matches a count made in plain R.
- Only fictional data (Example Pharma, the bundled sample studies).
