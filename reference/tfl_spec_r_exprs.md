# The R expressions of a SPEC

Every R expression of a study's or a report's SPEC, one row each, read
but never run (no data, no package loaded): the `!r` values, the fields
of R of the data and analysis rows and of a figure's data steps (`!r` or
not), the code a figure's cards make of an argument's text, and the
fields that name a function. It judges nothing; a check of the
expressions (which functions they call) is the caller's.

## Usage

``` r
tfl_spec_r_exprs(spec, study = NULL, resolved = FALSE)
```

## Arguments

- spec:

  A study (its folder, or
  [`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md)'s
  value): its own files' R and every report's of its `outputs` folder;
  or reports: report files (`.yml`), a folder of them, a report
  ([`tfl_output()`](https://ichirio.github.io/tflspec/reference/tfl_r.md),
  [`tfl_read_output()`](https://ichirio.github.io/tflspec/reference/tfl_read_output.md))
  or a list of reports.

- study:

  The study the reports belong to (its folder, or
  [`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md)'s
  value), for the functions its copy of the series registers and its ARD
  methods (column `registered`); its own files are not read. `NULL`:
  `spec` when it is a study, else the series' search folders and the
  core series' methods.

- resolved:

  `TRUE`: each report is also read as its template makes it (the report
  resolved,
  [`tfl_resolve_output()`](https://ichirio.github.io/tflspec/reference/tfl_resolve_output.md),
  which evaluates nothing), so that the text a template takes from its
  arguments and puts into its own R is a row at the place it lands. A
  report that cannot be resolved is a row `unreadable`. Needs `study`.
  Default `FALSE`.

## Value

A data frame, one row an expression (a string of a list of strings is a
row):

- `output_id`: the report (`NA` for the study's own files);

- `part` and `item`: the place by the file's keys (`data`,
  `data$adae_sub$where`; the study's: `study`,
  `data.yml: populations$SAF$where`);

- `kind`: `r` (a `!r` value), `field` (a field of R written without
  `!r`: `where`, `derive`, `then`, `code`, `args`, `post`, a figure data
  step's `where`, `expr`, `code`, `args`), `figure` (the code a figure
  card makes of an argument's text, `labels:`), `name` (a field that
  names a function: a card, a value `{fn:, package:}`, an analysis'
  `method`), `column` (a field of a data or analysis row, or of a row of
  data.yml, that names columns, a data set, an analysis set or a row –
  `id`, `parent`, `by`, `variables`, `strata`, `groups`, `dataset`,
  `data`, `population`, `population_id`, `from`, `subjects_in`,
  `denominator`, `add`, `keep`, `arrange`, `join` ... –: `expr` the
  names (of an id, the text), or `NULL` with an `error` when the text is
  no plain name (no id); also a name or a number that a card of
  tflspec's own puts into the program as it is, `time` of `km_curves`),
  `text` (the code a text stands for where a function looks it up,
  parses it or evaluates its braces: `fun: median` in `stat_summary()`
  is [`median()`](https://rdrr.io/r/stats/median.html), a facet's
  `AVISIT`, `"{f(x)}"` in any text; `inst/spec/text_code.csv` lists the
  arguments), `object` (the name the report gives a data row or an
  object of its own), `param` (a template argument whose declared kind
  is a number, a yes/no or a choice: `expr` `NULL` with an `error`
  naming the kind when the value is not of it; an argument of kind `r`
  is a `field` row, read as R; every other is a `plain` row, its text,
  which the resolved read finds again where the template puts it into
  its R) or `unreadable` (a place or a file that could not be read);

- `text`: the expression's text (a `name` row: the function as written);

- `expr`: a list column, the parsed expressions (a list: the statements,
  or the field's pieces – `args` and `derive` pieces by `|`, `post`
  steps), never evaluated; `NULL` when it does not read;

- `error`: why `expr` is `NULL` (the parser's message; of a `text` row,
  that the text is known only when the program runs), else `NA`;

- `package` (a `name` row: the function's package, `NA` when not given)
  and `registered` (a `name` row: `TRUE` when the study's series
  functions, or the function dictionary or the ARD methods tflspec ships
  (not one a study or an option adds), hold the function, its package
  matched); a `text` row: `TRUE` when the text stands where a function's
  name is taken and names a described function of the report's series;
  `NA` on the other rows.

Its attribute `own_functions` has the functions of the reports' series
by name: `TRUE` one with its description, `FALSE` one without.

## See also

[`tfl_check_spec()`](https://ichirio.github.io/tflspec/reference/tfl_check_spec.md),
which reads the same `!r` values for those that do not read.

## Examples

``` r
d <- tempfile("reports")
dir.create(d)
writeLines(c(
  "id: T-1",
  "kind: table",
  "template: {name: tflspec_v1/t_summary}",
  "label: Fictional summary",
  "data:",
  "  - id: adae_sub",
  "    from: ADAE",
  "    where: !r TRTEMFL == \"Y\"",
  "    derive: 'AGEGR = ifelse(AGE >= 65, \">=65\", \"<65\")'",
  "analysis:",
  "  - {id: A1, method: continuous, data: adae_sub, variables: [AGE]}"),
  file.path(d, "T-1.yml"))
tfl_spec_r_exprs(d)[, c("item", "kind", "text", "registered")]
#> mmrm() registered as emmeans extension
#> mmrm() registered as car::Anova extension
#> Registered S3 method overwritten by 'lme4':
#>   method           from
#>   na.action.merMod car 
#>                    item   kind                                     text
#> 1   data$adae_sub$where      r                           TRTEMFL == "Y"
#> 2  data$adae_sub$derive  field AGEGR = ifelse(AGE >= 65, ">=65", "<65")
#> 3    analysis$A1$method   name                               continuous
#> 4      data$adae_sub$id object                                 adae_sub
#> 5        analysis$A1$id column                                       A1
#> 6      analysis$A1$data column                                 adae_sub
#> 7 analysis$A1$variables column                                      AGE
#> 8    data$adae_sub$from column                                     ADAE
#>   registered
#> 1         NA
#> 2         NA
#> 3       TRUE
#> 4         NA
#> 5         NA
#> 6         NA
#> 7         NA
#> 8         NA
```
