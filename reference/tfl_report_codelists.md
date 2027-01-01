# A report's code lists

`tfl_report_codelists()` gives the code lists the ARD program of each
report is written with: the report's own (`codelists:` in its file, a
template's own lists among them), as the sheets' `codelists` rows hold
them, the reports in the TOC's order. No layer gives a report a list. A
report that reads a variable the study's own lists (`spec/defaults.yml`
`codelists:`) name, and does not define it itself, takes that list by
the variable's name in its programs; those are not rows the report
wrote, and are not in this result. The levels of the other ADaM columns
come from the study's ADaM metadata (`adam_meta:`, `study$adam`).

## Usage

``` r
tfl_report_codelists(study, outputs = NULL, rows = NULL)
```

## Arguments

- study:

  The study's spec, as
  [`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md)
  reads it.

- outputs:

  The reports, as
  [`tfl_sheets_from_spec()`](https://ichirio.github.io/tflspec/reference/tfl_sheets_from_yaml.md)
  takes them: a list of `tfl_output` named by id. `NULL` (default): the
  study's own files, read as
  [`tfl_sheets_from_yaml()`](https://ichirio.github.io/tflspec/reference/tfl_sheets_from_yaml.md)
  reads them.

- rows:

  The reports' own code list rows (the sheets' `codelists`, a template's
  lists among them), when the caller has them: the sheets are then not
  made again. The result keeps the columns of `rows`, and a row of a
  report not in `outputs` stays. The rows of a variable with a `list`
  cell (a reference to one of the study's lists) are made again from the
  study's list, whatever their codes and labels say; a list or code the
  study has not got stops. `NULL` (default): made from `outputs`.

## Value

A data frame of the sheets' `codelists` rows (`output_id`, `variable`,
`value`, `label`, `order`, `under`, `list`: a reference to one of the
study's lists as its rows, the study's codes and labels, `list` naming
it), the reports in the TOC's order; every row has its report (no `NA`
`output_id`), and zero rows when no report has a list.
[`tfl_ard_code()`](https://ichirio.github.io/tflspec/reference/tfl_ard_code.md)
and
[`tfl_build_ard()`](https://ichirio.github.io/tflspec/reference/tfl_build_ard.md)
write a study's ARD with these.

## Details

The ARD holds each row's `value` (the code); its `label` is applied by
the report's table plan (`plan_labels`), and by a figure's legend.

The ARD side takes the codes only: the ARD program writes each list as
its codes in their order (`cl_sex <- c("F", "M")`), and the ARD's
fingerprint
([`tfl_ard_spec_hash()`](https://ichirio.github.io/tflspec/reference/tfl_ard_spec_hash.md))
counts the codes, their order and `under`, never a label. A change of
labels alone leaves the ARD up to date; the labels go into the report
program's `plan_labels()`. A report's list that none of its steps uses
(its data, analyses, content or figure) is a warning, naming the
variable.

## Examples

``` r
d <- system.file("extdata", "spec-yaml", package = "tflspec")
tfl_report_codelists(tfl_read_study_spec(d))
#>   output_id variable   value          label order under list
#> 1  T-14-1-1   TRT01A  Drug X  Drug X 200 mg     1  <NA> <NA>
#> 2  T-14-1-1   TRT01A Control Control 100 mg     2  <NA> <NA>
```
