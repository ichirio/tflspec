# Write a report's analysis set

Writes the set where
[`tfl_report_set()`](https://ichirio.github.io/tflspec/reference/tfl_report_set.md)
reads it, in one place:

1.  a report whose data is a map that reads subjects' records (a
    figure's, a listing's): the map's `population`, unless the map names
    none and its subjects rows carry the set (then those rows, 3);

2.  a template report: its template's set parameter (the one that fills
    the template's subjects row, found from the template, not by a
    name), where `template:` gives it (directly under it, a part, a step
    section such as `data:`), else where a new argument goes – never a
    second copy; a template with none: a report data row of the
    template's subjects row's id, over the template's (`study` needed);

3.  a report of its own rows (a report SPEC's table): the rows that
    carry the report's current set (a row of no other's subjects that
    names it); none: every row that makes its subjects – of ADSL or of
    the set's dataset, of no other's subjects and no code – and names no
    set. A row of another set (a denominator) keeps its own when a BIGN
    analysis says the report's set. Rows of several sets and no BIGN
    analysis to say the report's are all the report's (one set a report;
    a second needs a BIGN analysis): each takes the set, which replaces
    theirs, so the report has one set again.

A template report's own data row over the template's subjects row gives
no set of its own once the argument is written (written once); a data
map that says the set beside it (a figure's) says the same set. It never
writes `common:`; a `common: population` the report has is taken away
(the set is then written once). A second call with the same set changes
nothing.

## Usage

``` r
tfl_set_report_set(output, population, study = NULL)
```

## Arguments

- output:

  A report: a
  [`tfl_output()`](https://ichirio.github.io/tflspec/reference/tfl_r.md)
  (or its list, as
  [`tfl_read_output()`](https://ichirio.github.io/tflspec/reference/tfl_read_output.md)
  gives it).

- population:

  The set's id (`"SAF"`); `NA` or `NULL` takes the set away.

- study:

  The study
  ([`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md)),
  or `NULL`: a set it does not register stops; its sets' datasets say
  which rows make subjects (a set defined on ADPC), and a template with
  no set parameter is resolved with it.

## Value

The report, its set written.

## See also

[`tfl_report_set()`](https://ichirio.github.io/tflspec/reference/tfl_report_set.md)

## Examples

``` r
o <- tfl_output("T-1", "table", template = NULL, ard = list(
  analysis_data = list(list(id = "adsl_saf", from = "ADSL", population = "SAF"))))
o <- tfl_set_report_set(o, "FAS")
o$ard$analysis_data[[1]]$population
#> [1] "FAS"
```
