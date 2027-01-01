# The study's code lists a report refers to

Every name of the study's code lists (`spec/defaults.yml` `codelists:`,
`study$codelists`) that a report writes itself: a code list that refers
to one of the study's (`SEX: {list: SEX}`), each code it picks from it
(`{list: AGEGR1, codes: [">=65", "<65"]}`), and each `study$codelists$X`
(or `study$codelists[["X"]]`) in the report's own R text (`!r`),
wherever the report has it (its content, its template's arguments, ...).
A name that is not written out (`study$codelists[[v]]`) is not one. What
a template gives by default (`demog`'s `value_labels`) is not the
report's: a list the study has not got is left out of it when the report
is resolved
([`tfl_resolve_output()`](https://ichirio.github.io/tflspec/reference/tfl_resolve_output.md)),
and it is not listed here.
[`tfl_check_spec()`](https://ichirio.github.io/tflspec/reference/tfl_check_spec.md)
gives an `error` row for each name or code the study has not got.

## Usage

``` r
tfl_study_refs(output)
```

## Arguments

- output:

  A report as read,
  [`tfl_read_output()`](https://ichirio.github.io/tflspec/reference/tfl_read_output.md)
  (not resolved: resolved, its references are rows and its template's
  defaults are in it).

## Value

A data frame, a row a reference: `part` (`"codelists"` for the report's
code lists, else the report's key that holds the R text: `"content"`,
`"template"`, ...), `item` (the variable of a code list; for R text,
where it is under `part`, such as `plan_labels / SEX`), `list` (the
study's list) and `code` (a code picked from it; `NA` for the list
itself). A list's row comes before its codes' rows. Zero rows when the
report refers to none.

## See also

[`tfl_check_spec()`](https://ichirio.github.io/tflspec/reference/tfl_check_spec.md),
[`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md)

## Examples

``` r
o <- tfl_output("T-1", "table", template = NULL,
  codelists = list(SEX = list(list = "SEX"),
                   AGEGR1 = list(list = "AGEGR1", codes = list(">=65", "<65"))),
  content = list(tfl_item("plan_labels", list(RACE = tfl_r("study$codelists$RACE")))))
tfl_study_refs(o)
#>        part               item   list code
#> 1 codelists                SEX    SEX <NA>
#> 2 codelists             AGEGR1 AGEGR1 <NA>
#> 3 codelists             AGEGR1 AGEGR1 >=65
#> 4 codelists             AGEGR1 AGEGR1  <65
#> 5   content plan_labels / RACE   RACE <NA>
```
