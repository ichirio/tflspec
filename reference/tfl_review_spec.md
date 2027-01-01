# Review a study's definition

Lists, for the whole study, what is wrong with its definition (`error`:
it cannot be used – every problem the constructors
[`tfl_table_spec()`](https://ichirio.github.io/tflspec/reference/tfl_table_spec.md),
[`tfl_ard_spec()`](https://ichirio.github.io/tflspec/reference/tfl_ard_spec.md)
and
[`tfl_listing_spec()`](https://ichirio.github.io/tflspec/reference/tfl_listing_spec.md)
stop or report on), what is valid but probably wrong (`check`), and what
is missing and has to be set by hand (`hand`). Nothing stops: a
definition that cannot be built is reviewed as the sheets it is. Each
rule judges a report from its definition and the catalogs only; the
checks against the study's data and its ARD run are tflplanner's study
review. The rules are
[`tfl_review_rules()`](https://ichirio.github.io/tflspec/reference/tfl_review_rules.md).

## Usage

``` r
tfl_review_spec(
  spec = NULL,
  ard = NULL,
  listings = NULL,
  output_id = NULL,
  rules = NULL
)
```

## Arguments

- spec:

  The table definition: a
  [`tfl_table_spec()`](https://ichirio.github.io/tflspec/reference/tfl_table_spec.md)
  or a list of its sheets (`tables`, `variables`, `cells` ...). A list
  may have one more element, `_templates` (`output_id`, `template`: the
  template each report was expanded from;
  [`tfl_sheets_from_spec()`](https://ichirio.github.io/tflspec/reference/tfl_sheets_from_yaml.md)
  with `templates = "expand"` makes it), a
  [`tfl_table_spec()`](https://ichirio.github.io/tflspec/reference/tfl_table_spec.md)
  the same table as its attribute `"templates"`: the rules T02 and T04
  then say nothing of a name that stands in the report's template
  itself, whether or not its block is on. Without it every row is
  judged.

- ard:

  The ARD definition: a
  [`tfl_ard_spec()`](https://ichirio.github.io/tflspec/reference/tfl_ard_spec.md)
  or a list of its five sheets.

- listings:

  The listing definition: a
  [`tfl_listing_spec()`](https://ichirio.github.io/tflspec/reference/tfl_listing_spec.md)
  or a list of its two sheets.

- output_id:

  Only these reports; `NULL` reviews every report the sheets name, and
  the study-wide rows (`output_id` `NA`: the defaults, the data).

- rules:

  Only these rules: their ids (`"T03"`) or areas (`"table"`).

## Value

A `tfl_review`: a data frame, one row per item – `output_id`, `level`
(`error`, `check`, `hand`), `area` (`report`, `codelists`, `ard`,
`ard_run`, `table`, `listing`, `figure`, `data`, `spec`), `sheet`, `row`
(the row's key, as the sheet is keyed: the variable, the analysis_id,
`variable / context / row` on `cells`), `field` (the column), `message`,
`template` (the sentence the values fill: the rule's message or one of
[`tfl_review_templates()`](https://ichirio.github.io/tflspec/reference/tfl_review_templates.md)),
`hint`, `rule`, `draft` (`FALSE`: set by an import for the rows it
brings), `args` (the values that fill `template`, for a translation) and
`fix` (a one-step fix, where a rule gives one). Errors first, then
checks, then what to set by hand; within a level by report and sheet.

## See also

[`tfl_review_rules()`](https://ichirio.github.io/tflspec/reference/tfl_review_rules.md)

## Examples

``` r
ard <- list(
  datasets = data.frame(dataset = "ADSL", path = "adsl.rds"),
  populations = data.frame(population_id = "SAF", dataset = "ADSL",
                           where = 'SAFFL == "Y"'),
  analyses = data.frame(output_id = "T-1", analysis_id = "AGE",
                        method = "continuous", population_id = "SAF",
                        dataset = "ADSL", by = "TRT01A",
                        variables = "AGE | TRT01A"))
r <- tfl_review_spec(ard = ard)
as.data.frame(r)[, c("output_id", "level", "rule", "message")]
#>   output_id level rule                                    message
#> 1       T-1 check  A06 AGE groups by TRT01A and also analyses it.
summary(r)
#>   output_id error check hand
#> 1       T-1     0     1    0
```
