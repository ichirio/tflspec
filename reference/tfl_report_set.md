# A report's analysis set

The set a report is of, as its data says it (the set lives on the data
stage): a data map's own `population` (a figure's, a listing's); else
the one set the data rows that make its subjects carry (a table's;
several: the set of the row its BIGN analysis reads); for a template
report, its template's set parameter (the one that fills the template's
subjects row), else its own data row over the template's subjects row,
else the template's own default (demog's SAF, orr's ITT). One rule for
every kind; the sheets' population column, the page's set line and the
checks read the same.

## Usage

``` r
tfl_report_set(output, study = NULL)
```

## Arguments

- output:

  A report: a
  [`tfl_output()`](https://ichirio.github.io/tflspec/reference/tfl_r.md)
  (or its list, as
  [`tfl_read_output()`](https://ichirio.github.io/tflspec/reference/tfl_read_output.md)
  gives it).

- study:

  The study
  ([`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md)),
  or `NULL`. With it, the study's copies of the templates are read (a
  template file's default as the study's series gives it).

## Value

The set's id (`"SAF"`), `NA` for none.

## See also

[`tfl_set_report_set()`](https://ichirio.github.io/tflspec/reference/tfl_set_report_set.md)
to write it.

## Examples

``` r
o <- tfl_output("T-1", "table", template = NULL, ard = list(
  analysis_data = list(list(id = "adsl_saf", from = "ADSL", population = "SAF")),
  analyses = list(list(id = "BIGN", method = "categorical", data = "adsl_saf",
                       variables = "TRT01A"))))
tfl_report_set(o)
#> [1] "SAF"
```
