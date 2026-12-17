# Adding a template

This guide takes you from nothing to a template in a pull request. A person
or an agent can follow it step by step. Read `CONTRIBUTING.md` first for the
workflow and the rules (branch from `next` and open the pull request against
`next`, no `Version:` or `NEWS.md` change, fictional data only, ASCII-only R
source). `AGENTS.md` has the git steps.

Commands run from the package root. Where a step names a function, find it
by name: line numbers move.

A template is a YAML file in a series. The series that ships with tflspec is
`inst/series/tflspec_v1/`. The old R registry (`tfl_tpl()`, the 29 R
templates and the FDA STF alias catalog) is frozen. YAML templates replace
it one by one, and it is not described here.

The code that reads a template file is `R/tpl_chain.R` (the `extends:` chain
and how its files merge) and `R/tpl_resolve.R` (a report's values over the
template). Its keys are in `R/spec_keys.R`, part "template".

## 1. What a template is

Every file in `templates/` is a **definition**. A definition may write
`extends: <name>`, the name of one other definition of the same series.
The chain can be any depth. The code reads the chain and merges it from the
root down (section 5 has the merge rules). There are three roles.

- A **style definition** holds the page or the look, not both: a page
  style (`page_standard` ...) or a kind's look (`style_table`,
  `style_figure`). It has no processing.
- A **layout template** is a processing definition and its parameter
  definitions. It extends a page style and a look side by side
  (`extends: [page_standard, style_table]`; their steps may not
  overlap). The
  processing has up to four steps: `data`, `analysis`, `content` and `page`.
  The parameters are the arguments of that processing.
- A **report template** extends a layout template and gives defaults for its
  parameters and for its data rows. It adds no processing.

A report template is not a variant switch. It is its own template, with its
own file and name, and a report calls it as it calls a layout template.

What each step does:

- `data` makes the data rows the analysis reads (population, filters).
- `analysis` makes the ARD. The object that joins the study ARD is the one
  named `ard`. A report has one ARD.
- `content` makes what rtfreporter places. For a table it is a table plan
  that goes to `rtf_tables()`. For a figure it is an `rtfplot` object, the
  last item of the figure's content.
- `page` only places: which object goes where, and titles, footnotes, page
  breaks. It holds no drawing size. The size of a figure is in the style's
  `figure_style:` (`width`, `height` in `style_figure.yml`).

A figure layout such as `km_simple` has `figure: km_curves`, which names the
drawing, and has no `content` cards of its own.

What the template fixes and what it opens up follows from what the template
is for. Anything that would make it a different table is fixed. Everything
else is a parameter with a default. Style, borders, column widths and rows
per page are always parameters with defaults. The mapping of variables and
the analysis variables have no default, so they are required parameters.

The percentage denominator is written out in the layout template. Two
parameters set it: `col_header_n_data` (default `adsl_sub`), the data row
the `BIGN` item counts for the column headers, and `denominator`, the data
row the percentages divide by. When `denominator` is empty, the percentages
use `col_header_n_data`. A derived name, `denominator_row`, holds the
result (see `t_summary.yml`).

## 2. Shipped layout templates

Seven layout templates ship in `inst/series/tflspec_v1/templates/`.

| File | Makes |
|------|-------|
| `t_summary.yml` | continuous and categorical summary tables |
| `t_hierarchy.yml` | records counted in a hierarchy (such as SOC and PT) |
| `t_shift.yml` | shift tables |
| `l_records.yml` | listings |
| `f_km.yml` | Kaplan-Meier figure, drawn from the data's steps |
| `f_km_fn.yml` | Kaplan-Meier figure |
| `f_forest_hr.yml` | forest plot of hazard ratios |

The other files are not layout templates. The style definitions are the
page styles `page_standard` and `page_small` (Letter paper; a report
on A4 sets `paper_size` in its `page:`; every page value written, so that a company's series changes
them there), and the looks `style_table` and
`style_figure`. The `sample_*` files show how a series
function is called (and `sample_dm_rows` and `sample_shift_fn` extend a
layout). A company may delete the samples from its copy.

The examples below use `t_summary` (a table) and `km_simple` (a figure).
Read one of them next to this guide.

`series.yml` in the same folder holds the series' shared values (`values:`)
and a one-line description of each (`descriptions:`). A template reads one of
them with `!series <key>`, for example `default: !series population_safety`.

## 3. The files to add

1. `inst/series/tflspec_v1/templates/<name>.yml`. Its `name:` key and the
   file name are the same name. A report calls it `tflspec_v1/<name>`.
2. Only if the template needs a new shared value: the value under `values:` in
   `series.yml`, and its line under `descriptions:`. A description must belong
   to a key of `values:` (`test-series-files.R` checks it).
3. `tests/testthat/test-tpl-<name>.R` (section 7).
4. The same file, byte for byte, in each copy of the series:
   `inst/extdata/spec-yaml/series/tflspec_v1/templates/` and the test
   fixtures' `series/tflspec_v1/templates/` folders (`ai-init`, `twin`,
   `setup-family/study/spec`, `programs-family/study/sample/spec` and
   `programs-family/study/sample-company/spec`), in each folder's line
   endings. `test-series-copies.R` fails when a copy misses it or differs.

Nothing is registered anywhere else. The series folder is read as it is.

A definition file has these top-level keys. They are a closed list, the part
"template" of `R/spec_keys.R`: `name`, `label`, `extends`, `params`,
`groups`, `derive`, `check`, `data`, `analysis`, `content`, `page`, `figure`
and `figure_style`. A key that is not in the list stops with a message. This
is the start of `t_summary.yml`:

```yaml
name: t_summary
label: Summary
extends: [page_standard, style_table]
params:    # section 4
  ...
data:      # the steps, with "{param}" spots
  ...
analysis:
  ...
content:
  ...
page:
  titles: ~
  footnotes: ~
```

The `name:` is the file's name, and `extends:` names a definition of the
same series (the same folder). The series is closed: a name is never looked
for in another series.

A `"{name}"` in the steps is replaced by the value of the param `name`.
`derive:` and `check:` blocks (as in `t_hierarchy.yml`) compute helper
values and stop with a message when parameters do not fit together.

## 4. Params

Each param is an argument definition under `params:`. These are the keys, as
in `t_summary.yml`:

```yaml
params:
  population:
    type: string
    input: pick
    choices: populations
    default: !series population_safety
    step: data
    tier: usual
    description: The analysis set adsl_sub keeps (data.yml's populations).
  by:
    type: list<column>
    input: pick
    choices: vars(adsl_sub)
    required: true
    step: analysis
    tier: required
    description: The column variable(s); the groups across.
```

- `type`: what the value is (`string`, `number`, `logical`, `column`,
  `list<column>`, `map<string,string>`, `enum[a|b]`, `rows<...>` and so on).
- `input`: how a screen asks for it (`pick`, `text`, `table` or
  `condition`).
- `choices`: where the choices come from, for a `pick` or a `table`
  (`populations`, `vars(adsl_sub)`, `objects(data)`, `stats`, `fixed`, ...).
  The words are a closed list, `tfl_choice_sources()`; `test-series-files.R`
  checks them.
- `default`: the template's default. A required param has none and says
  `required: true`. A default that is the same in every report of the series
  is `!series <key>`. `default: ~` means "not given". A definition that
  extends this one and gives a required param a default must also write
  `required: false`, `tier: usual` and `unset: stop` (section 5).
- `step`: a tag, one of `data`, `analysis`, `content`, `page`. It says which
  step uses the param, and a screen groups the params by it. A report does
  not write the step.
- `sample`: a typical value to edit for each study (the variables of a
  demographics table), for a param with no `default:`. A new report made in
  full shows it (`tfl_report_params(sample = TRUE)`); resolving never uses it.
- `instead_of`: the params this one takes the place of (`col_header`:
  `[heading, value_header]`). A report that gives both is an error, and a full
  report writes only the ones in use. Do not write a `check:` for it.
- `only_with`: the params this one needs (`by_heading`: `by`). Given without
  them, it is an error; a full report leaves it out while they have no value.
- `tier`: `required`, `key`, `usual` or `other`; a screen shows the first
  ones first. `key` has a default but stays on top.
- `description`: one short sentence.

Rules for the params:

- Keep them few. The template has far fewer params than the functions it
  calls, because most of what those functions take is fixed by the
  template's purpose.
- Do not make the rounding or the fonts a param. They come from the study's
  setup.
- Do not put a variable list in a default when the variables depend on the
  study's data. Make it a required param.
- Write the denominator as params, as the shipped templates do:
  `col_header_n_data` with an explicit default (`adsl_sub`) and `denominator`
  (empty means the same row). Every analysis item that counts a percentage
  has `denominator: "{denominator_row}"`. A `BIGN` item counts
  `col_header_n_data`.

## 5. Defaults, and how a report uses a template

A default is written in the layout template as `default:`. A report
overrides it. The report writes the template's name and the values it
changes, flat under `template:`. It has no step sections (`analysis:`,
`content:`) and no `args:`:

```yaml
id: T-14-1-1
kind: table
template:
  name: tflspec_v1/t_summary
  from: ADSL
  by: [TRT01A]
  continuous: [AGE]
  categorical: [SEX]
```

This is the report that `tests/testthat/test-every-param-yaml.R` uses for
`t_summary` (`ep_reports`). For a figure, `km_simple`:

```yaml
id: F-14-2-1
kind: figure
template:
  name: tflspec_v1/f_km_fn
  from: ADTTE
  by: TRT01A
```

The report's values go over the template's defaults. For a map such as
`formats`, the report's names go over the series' names, and `!unset` removes
one. `~` means the param is not given, and the value above stays.

`tfl_template_resolve()` fills the `"{name}"` spots and returns a plain code
SPEC. `tfl_template_to_spec()` does it for a report in a study.

### How a chain of definitions merges

A definition that `extends:` another one is merged over it, key by key. The
rules are the header comment of `R/tpl_chain.R`. In short:

- Scalars (`label`, `figure`): the later definition replaces.
- `params`: by name. One param's definition is merged key by key, so
  `total: {default: true}` changes the default and keeps the type.
  `params: {x: !unset}` removes the param `x`.
- `data`, `analysis`, `groups`: rows by `id:`. A row with the same id is
  rewritten key by key. A new id is appended. `!unset {id: x}` removes the
  row `x`. A row with `code:` replaces the row whole.
- `content`: the cards. A card with an `id:` replaces the card of that id
  above it. The other cards are appended.
- `page`: the arguments of each call by name.
- `<key>: !unset` removes the key. `<key>: ~` is "not written": the value
  above stays.

A report is merged over its template the same way: its values over the
params' defaults, and its `data:` rows over the template's by `id:`.

### A report template

A **report template** is a definition that `extends:` a layout template and
gives defaults. It has two kinds of content and nothing else:

- `params:`: for a param of the layout, the key `default:` (and `required`
  and `tier`, see below). Give no `type:`. A param that no definition above
  types is an error in `tfl_check_spec()`.  Always write the source datasets
  (the params with `choices: study_data`: `from:`, and `subject_from:` where
  the layout reads records and subjects), also when the layout's default is
  the one meant: the definition then names the datasets it reads.
- `data:`: rows by `id:`, to set a key of a data row of the layout (the
  records kept, a filter).

It has no `analysis`, `content` or `page` of its own. They are the layout's.

A layout marks a param that has no default with `required: true`. Writing
only `default:` in the report template is not enough for the param's
definition. The key `required: true` stays, and the param's definition still
says required (`tfl_arg_defs()`, and so a screen). The report still builds,
because the default fills the value. To make the definition say it, write
`required: false` and `tier: usual` with the `default:`, and `unset: stop`:
a param that is not required is left out when a report unsets it, so
without `unset: stop` the layout's stop on a blank value is lost.

### Worked example: related TEAEs by SOC and PT

This table counts the related treatment-emergent events (`TRTEMFL == "Y"`
and `AEREL == "RELATED"`) by SOC and PT. It is `t_hierarchy` with
other defaults (read its header and its `rec_sub` row). The layout takes
the dataset (`from`, default `ADAE`), the levels (`hierarchy`, default
`[AEBODSYS, AEDECOD]`), the label of the first row (`any_row_label`) and
the records that are kept (`where`, the data row `rec_sub`'s `where:`;
none by default, canon 12-07) as params. The dataset and the levels are
already the ones this table needs. The report template still writes the
dataset, and sets two other defaults.

`inst/series/tflspec_v1/templates/ae_rel_soc_pt.yml`:

```yaml
name: ae_rel_soc_pt
label: Related TEAEs by SOC and PT
extends: t_hierarchy
params:
  from: {default: ADAE}
  where: {default: !r TRTEMFL == "Y" & AEREL == "RELATED"}
  any_row_label: {default: "Any related TEAE"}
```

`by` has no default, so a report gives it. A report that uses the template:

```yaml
id: T-14-3-2
kind: table
label: Related TEAEs by SOC and PT
codelists:
  TRT01A:
    - value: Drug X
    - value: Control
template:
  name: tflspec_v1/ae_rel_soc_pt
  from: ADAE
  population: SAF
  by: [TRT01A]
```

On the bundled `adsl` and `adae`, the ARD of this report holds these
numbers (the key is counted in plain R):

| | Drug X | Control |
|---|---|---|
| Subjects in the analysis set (SAF), the `BIGN` item | 80 | 78 |
| Subjects with a related TEAE, the `ANY` item | 76 (95.0) | 65 (83.3) |

There are 12 SOCs (the `L1` item). The ARD counts subjects, not records.
The related TEAE records (256 and 185) are a check of the filter in the key
only. The key in plain R:

```r
saf <- adsl[adsl$SAFFL == "Y", ]
k <- adae[adae$TRTEMFL == "Y" & adae$AEREL == "RELATED" &
            adae$USUBJID %in% saf$USUBJID, ]
k$TRT01A <- saf$TRT01A[match(k$USUBJID, saf$USUBJID)]
tapply(k$USUBJID, k$TRT01A, function(x) length(unique(x)))   # 76, 65
table(k$TRT01A)                                              # 256, 185
length(unique(k$AEBODSYS))                                   # 12
```

Match `AEREL` exactly. Its values are `RELATED` and `NOT RELATED`, so
`grepl("RELATED", AEREL)` keeps both.

This example is the shape of a report template. This guide does not ship the
file. A pull request adds the file `ae_rel_soc_pt.yml` and its test (sections
3 and 7).

## 6. Choosing the template's size

Make a new layout template when no existing layout can make the output by
changing its params. If an existing layout does it with other defaults or
other data rows, write a report template that extends it, as in the example
above. Do not copy the layout file.

A definition that extends a layout and also changes its processing (an
analysis row, a card, a param's type) is a layout template that extends
another layout. `sample_dm_rows.yml` and `sample_shift_fn.yml` are two. Use
it only when the processing has to change.

## 7. Tests to add

The tests that already cover every shipped template are:

- `test-series-files.R`: every file in the series parses, every layout
  template has its keys, a `BIGN` item and ids on its items, every param is a
  closed argument definition, and every `"{x}"` in the data and analysis steps
  names a param.
- `test-every-param-yaml.R`: every param of every template is written to YAML,
  read back, and changes the generated code.

Add your template to them:

1. In `test-series-files.R`:
   - A layout template that does not extend another layout: raise the count
     in `expect_length(ts, 10L)`, and add the file to `no_analysis` if the
     template has no `analysis` step.
   - A definition that extends a layout (a report template, such as
     `ae_rel_soc_pt`): add the file to the `expect_setequal(names(lay), ...)`
     of "a layout that extends a layout". The count does not change.
2. In `test-every-param-yaml.R`, add a line to `ep_reports`: the report of
   your template with its required params. If a param changes nothing in the
   code, say why in `ep_allow`. If a param needs a value the sample maker
   cannot make, add it to `helper-arg-samples.R` as `<name>.<param>`. A
   report template needs them for the params it gives a default (another
   value than the default, as `ae_rel_soc_pt.from`) and for those its
   layout has there already (copy `t_hierarchy.hierarchy` and
   `t_hierarchy.analysis_ids` under the new name).
3. Write `tests/testthat/test-tpl-<name>.R`. Model it on
   `test-tpl-hierarchy.R` (a table; its helpers `hier_study()`,
   `hier_report()` and `hier_run()` are the steps below) or `test-tpl-km-1.R`
   (a figure):
   - build a study of the bundled sample data (the file has the helpers),
   - write a report of the template, copy the series into the study
     (`copy_series_templates()`, in `helper-series-copy.R`), resolve it
     (`tfl_template_to_spec()`),
   - build the ARD (`tfl_build_ard()`) and, for the table or figure itself,
     run it (`tfl_run_output()`),
   - compare the numbers with a key counted in plain R from the bundled data
     (`adsl`, `adae` and so on). Never take the expected numbers from the
     template's own output.

   The test skips without `haven`, `cards` and `rtfreporter`, as the
   existing files do.

Use the fictional sample data only (Example Pharma, the bundled studies).

## 8. How to check it

Install the package again after you change anything under `R/` or `inst/`
(the new template's YAML too), because the tests read the installed copy.

```r
devtools::install()
Sys.setenv(NOT_CRAN = "true")
for (f in c("series-files", "series", "every-param-yaml", "tpl-<name>")) {
  testthat::test_dir("tests/testthat", filter = f,
                     package = "tflspec", load_package = "installed")
}
lintr::lint_package()
```

To look at the template by hand:

- `tfl_series_read("tflspec_v1")` reads `series.yml`.
- `tfl_template_resolve(report, study = study_dir)` shows the code SPEC the
  report becomes.
- `tfl_check_spec(study_dir)` checks the study's SPEC, and
  `tfl_check_spec(study_dir, output_id = "<id>", build = TRUE)` builds the
  ARD of one report.
- `tfl_run_output("<id>", dir = study_dir)` runs the report to its RTF.

If you changed roxygen text, run `devtools::document()` and stage only the
files you touched. Do not stage an Rd file that `document()` rewrote without
a change of yours.

Then open the pull request against `next` as `CONTRIBUTING.md` describes.

## 9. What the Shiny app needs

Nothing. tflplanner reads the series. A template shows up as soon as the
package with it is installed.

## Checklist

- `templates/<name>.yml` with `name:` the same as the file name, and
  `extends:` a definition of the same series.
- Every param of a layout has `type`, `input`, `step`, `tier` and
  `description`; a required param has no default. A report template gives a
  default with `required: false`, `tier: usual` and `unset: stop`, and no
  `type:`.
- The denominator is an explicit param (`col_header_n_data`, `denominator`).
- A new shared value is in `series.yml` under `values:` and `descriptions:`.
- The template is in `ep_reports` and in the lists of `test-series-files.R`,
  and its file is in every copy of the series (section 3).
- A test file with a key counted in plain R, on fictional data.
- The tests of section 8 pass and `lintr::lint_package()` is clean.
- No change to `Version:` or `NEWS.md`.
