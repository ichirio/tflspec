# Adding a template to tflspec_v1

This guide is for adding a template to `tflspec_v1` itself, the series that
ships with tflspec: the copies of the series, the tests to add, and what the
Shiny app needs. A person or an agent can follow it step by step. Read
`CONTRIBUTING.md` first for the workflow and the rules (branch from `next`
and open the pull request against `next`, no `Version:` or `NEWS.md` change,
fictional data only, ASCII-only R source). `AGENTS.md` has the git steps.

How to write a template, for any series, is in
`vignettes/articles/series-authoring.Rmd` ("Writing a series"): the folder,
the template file and its keys, the four steps, the params, the cards, and
the R functions of a series. Read it first. This guide has only what
`tflspec_v1` adds to it.

Write the template's content with plan cards. A function that builds content
is only a sample of a figure, kept next to the card version of the same
purpose (`f_km` and `f_km_fn`). Do not add one for a table. Add a function
only for something complex that cards cannot do yet, and say in its label
that it is a sample and which template to use.

Commands run from the package root. Where a step names a function, find it
by name: line numbers move.

A template is a YAML file of a series. The old R registry templates are
no longer in the package (they are kept in `attic/`, which is not built).

## 1. The files to add

1. `inst/series/tflspec_v1/templates/<name>.yml`. Its `name:` key and the
   file name are the same name. A report calls it `tflspec_v1/<name>`.
2. Only if the template needs a new shared value: the value under `values:` in
   `series.yml`, and its line under `descriptions:`. A description must belong
   to a key of `values:` (`test-series-files.R` checks it).
3. `tests/testthat/test-tpl-<name>.R` (section 2).
4. The same file, byte for byte, in each copy of the series:
   `inst/extdata/spec-yaml/series/tflspec_v1/templates/` and the test
   fixtures' `series/tflspec_v1/templates/` folders (`ai-init`, `twin`,
   `setup-family/study/spec`, `programs-family/study/sample/spec` and
   `programs-family/study/sample-company/spec`), in each folder's line
   endings. `test-series-copies.R` fails when a copy misses it or differs.

Nothing is registered anywhere else. The series folder is read as it is.

## 2. Tests to add

The tests that already cover every shipped template are:

- `test-series-files.R`: every file in the series parses, every layout
  template has its keys, a `BIGN` item and ids on its items, every param is a
  closed argument definition, and every `"{x}"` in the data and analysis steps
  names a param.
- `test-every-param-yaml-1.R` to `-3.R`: every param of every template is written to YAML,
  read back, and changes the generated code.
- `test-series-copies.R`: every copy of the series is the same as
  `inst/series/tflspec_v1/`.

Add your template to them:

1. In `test-series-files.R`:
   - A layout template that does not extend another layout: raise the count
     in `expect_length(ts, 10L)`, and add the file to `no_analysis` if the
     template has no `analysis` step.
   - A definition that extends a layout (a report template): add the file to
     the `expect_setequal(names(lay), ...)` of "a layout that extends a
     layout". The count does not change.
2. In `helper-every-param.R`, add a line to `ep_reports`: the report of
   your template with its required params. If a param changes nothing in the
   code, say why in `ep_allow` (`helper-every-param-walk.R`). If a param needs a value the sample maker
   cannot make, add it to `helper-arg-samples.R` as `<name>.<param>`. A
   report template needs them for the params it gives a default (another
   value than the default) and for those its layout has there already (copy
   `t_hierarchy.hierarchy` and `t_hierarchy.analysis_ids` under the new name).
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

## 3. How to run the tests

Install the package again after you change anything under `R/` or `inst/`
(the new template's YAML too), because the tests read the installed copy.

```r
devtools::install()
Sys.setenv(NOT_CRAN = "true")
for (f in c("series-files", "series-copies", "series", "every-param-yaml", "tpl-<name>")) {
  testthat::test_dir("tests/testthat", filter = f,
                     package = "tflspec", load_package = "installed")
}
lintr::lint_package()
```

To look at the template by hand, see "Checking and running" in the article.

If you changed roxygen text, run `devtools::document()` and stage only the
files you touched. Do not stage an Rd file that `document()` rewrote without
a change of yours.

Then open the pull request against `next` as `CONTRIBUTING.md` describes.

## 4. What the Shiny app needs

Nothing. tflplanner reads the series. A template shows up as soon as the
package with it is installed.

## Checklist (tflspec_v1 only)

The checklist of the article covers the template file itself. In addition:

- A new shared value is in `series.yml` under `values:` and `descriptions:`.
- The template is in `ep_reports` and in the lists of `test-series-files.R`,
  and its file is in every copy of the series (section 1).
- A test file with a key counted in plain R, on fictional data.
- The tests of section 3 pass and `lintr::lint_package()` is clean.
- No change to `Version:` or `NEWS.md`.
