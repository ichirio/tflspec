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

## 1. What a template is

There are two kinds of template.

- A **layout template** is a processing definition and its parameter
  definitions. The processing has four steps: `data`, `analysis`, `content`
  and `page`. The parameters are the arguments of that processing.
- A **report template** names one layout template of the same series and
  gives defaults for its parameters. It adds no processing. It is a report
  with the same shape as a study's report.

A template is not a variant of another one. A template that differs only in
its defaults is its own template. It does not depend on the template it was
copied from.

What each step does:

- `data` makes the data rows the analysis reads (population, filters).
- `analysis` makes the ARD. The object that joins the study ARD is the one
  named `ard`. A report has one ARD.
- `content` makes what rtfreporter places. For a table it is a table plan
  that goes to `rtf_tables()`. For a figure it is an `rtfplot` object.
- `page` only places: which object goes where, and titles, footnotes, page
  breaks.

What the template fixes and what it opens up follows from what the template
is for. Anything that would make it a different table is fixed. Everything
else is a parameter with a default. Style, borders, column widths and rows
per page are always parameters with defaults. The mapping of variables and
the analysis variables have no default, so they are required parameters.

The percentage denominator is written out in the layout template. It is a
parameter with an explicit default, such as `denominator: adsl_sub` in
`tflspec_summary`.

## 2. Shipped layout templates

Seven layout templates ship in `inst/series/tflspec_v1/templates/`.

| File | Makes |
|------|-------|
| `tflspec_summary.yml` | continuous and categorical summary tables |
| `tflspec_hierarchy.yml` | records counted in a hierarchy (such as SOC and PT) |
| `tflspec_shift.yml` | shift tables |
| `tflspec_listing.yml` | listings |
| `km_simple.yml` | Kaplan-Meier figure |
| `km_cards.yml` | Kaplan-Meier figure, built from cards |
| `forest_hr.yml` | forest plot of hazard ratios |

The examples below use `tflspec_summary` (a table) and `km_simple` (a figure).
Read one of them next to this guide.

`series.yml` in the same folder holds the series' shared values (`values:`)
and a one-line description of each (`descriptions:`). A template reads one of
them with `!series <key>`, for example `default: !series population_safety`.

## 3. The files to add

1. `inst/series/tflspec_v1/templates/<name>.yml`. The `template:` key and the
   file name are the same name. A report calls it `tflspec_v1/<name>`.
2. Only if the template needs a new shared value: the value under `values:` in
   `series.yml`, and its line under `descriptions:`. A description must belong
   to a key of `values:` (`test-series-files.R` checks it).
3. `tests/testthat/test-tpl-<name>.R` (section 7).

Nothing is registered anywhere else. The series folder is read as it is.

A template file has these top-level keys, as in `tflspec_summary.yml`:

```yaml
template: tflspec_summary
label: Summary
params:    # section 4
  ...
extends: !series extends
style: !series style
data:      # the four steps, with "{param}" spots
  ...
analysis:
  ...
content:
  ...
page:
  titles: ~
  footnotes: ~
```

A `"{name}"` in the steps is replaced by the value of the param `name`.
`derive:` and `check:` blocks (as in `tflspec_hierarchy.yml`) compute helper
values and stop with a message when parameters do not fit together.

## 4. Params

Each param is an argument definition under `params:`. These are the keys, as
in `tflspec_summary.yml`:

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
  is `!series <key>`. `default: ~` means "not given".
- `step`: a tag, one of `data`, `analysis`, `content`, `page`. It says which
  step uses the param, and a screen groups the params by it. A report does
  not write the step.
- `tier`: `required`, `usual` or `other`; a screen shows the first two
  first.
- `description`: one short sentence.

Rules for the params:

- Keep them few. The template has far fewer params than the functions it
  calls, because most of what those functions take is fixed by the
  template's purpose.
- Do not make the rounding or the fonts a param. They come from the study's
  setup.
- Do not put a variable list in a default when the variables depend on the
  study's data. Make it a required param.
- Write the denominator as a param with an explicit default (for example
  `denominator`, default `adsl_sub`), and use it in the analysis items. The
  shipped templates also name a `BIGN` item and point `denominator:` of the
  other items at it.

Planned: when a template has more than one object, the params shared by
several steps or objects are written at the top of `params:`, and the params
of one object are grouped under that object's fixed name. The tag `step:`
stays on each param. The shipped templates make one object each, so their
params are all at the top. Canon: PRINCIPLES.md, 11-28 row "Params of a
template with several objects".

## 5. Defaults, and how a report uses a template

A default is written in the template as `default:`. A report overrides it.
The report writes the template and the values it changes:

```yaml
id: T-14-1-1
kind: table
template:
  name: tflspec_v1/tflspec_summary
  analysis:
    by: [TRT01A]
    continuous: [AGE]
    categorical: [SEX]
```

This is the report that `tests/testthat/test-every-param-yaml.R` uses for
`tflspec_summary`. For a figure, `km_simple`:

```yaml
id: F-14-2-1
kind: figure
template:
  name: tflspec_v1/km_simple
  analysis:
    by: TRT01A
```

The report's values go over the template's defaults. For a map such as
`formats`, the report's names go over the series' names, and `!unset` removes
one. `~` means the param is not given.

`tfl_template_resolve()` fills the `"{name}"` spots and returns a plain code
SPEC. `tfl_template_to_spec()` does it for a report in a study.

Planned: a **report template** is a file in the series that holds
`layout_template: <layout>` (a layout template of the same series, one level
only) and the defaults for it, in the same form as a report's `template:`
block. A report would write `template: {name: <report template>, <shared
params>, <object>: {...}}` with no step sections and no `args:`. The code
does not read these yet: today a report names a layout template directly,
and the step sections (`analysis:`, `content:`) are accepted. Canon:
PRINCIPLES.md, 11-28 row "The roles of layout and report templates" and
11-29 rows on the one form and on the same series.

`content` of a figure ends with an `rtfplot` card (it replaced
`tfl_image`, #1033 P3). Planned: `page` holds the placing and no drawing
size. Canon:
PRINCIPLES.md, 11-29 row "content makes what rtfreporter places".

Planned: the study ARD takes only the object named `ard`. Canon:
PRINCIPLES.md, 11-29 row "the ARD of a study".

## 6. Choosing the template's size

Make a new layout template when no existing layout can make the output by
changing its params. If an existing layout does it with other defaults, that
is a report template (Planned, above). Until the code reads report
templates, write it as a report of the layout template, with its values in
the report.

## 7. Tests to add

The tests that already cover every shipped template are:

- `test-series-files.R`: every file in the series parses, every template has
  its keys, a `BIGN` item and ids on its items, every param is a closed
  argument definition, and every `"{x}"` in the data and analysis steps names a param.
- `test-every-param-yaml.R`: every param of every template is written to YAML,
  read back, and changes the generated code.

Add your template to them:

1. In `test-series-files.R`, raise the count in
   `expect_length(ts, 7L)` and add the file to `no_analysis` if the
   template has no `analysis` step.
2. In `test-every-param-yaml.R`, add a line to `ep_reports`: the report of
   your template with its required params. If a param changes nothing in the
   code, say why in `ep_allow`. If a param needs a value the sample maker
   cannot make, add it to `helper-arg-samples.R`.
3. Write `tests/testthat/test-tpl-<name>.R`. Model it on
   `test-tpl-hierarchy.R` (a table) or `test-tpl-km-cards.R` (a figure):
   - build a study of the bundled sample data (the file has the helpers),
   - write a report of the template, copy the series into the study
     (`tfl_copy_templates()`), resolve it (`tfl_template_to_spec()`),
   - build the ARD (`tfl_build_ard()`) and, for the table or figure itself,
     run it (`tfl_run_output()`),
   - compare the numbers with a key counted in plain R from the bundled data
     (`adsl`, `adae` and so on). Never take the expected numbers from the
     template's own output.

   The test skips without `haven`, `cards` and `rtfreporter`, as the
   existing files do.

Use the fictional sample data only (Example Pharma, the bundled studies).

## 8. How to check it

Install the package again after you change anything under `R/` or `inst/`,
because the tests read the installed copy.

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

- `templates/<name>.yml` with `template:` the same as the file name.
- Every param has `type`, `input`, `step`, `tier` and `description`; a
  required param has no default.
- The denominator is an explicit param.
- A new shared value is in `series.yml` under `values:` and `descriptions:`.
- The template is in `ep_reports` and the counts of `test-series-files.R`.
- A test file with a key counted in plain R, on fictional data.
- The tests of section 8 pass and `lintr::lint_package()` is clean.
- No change to `Version:`, `NEWS.md` or the AI manuals' version line.
