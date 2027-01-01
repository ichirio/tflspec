# The rules of the review

The catalog of what
[`tfl_review_spec()`](https://ichirio.github.io/tflspec/reference/tfl_review_spec.md)
checks: each rule's id, its level (`error`: the definition cannot be
used; `check`: valid, probably wrong; `hand`: something the rules
require is missing, to be set by hand), its area, what it needs (`spec`:
the definition, `catalog`: the methods and statistics), which package
runs it (`tflspec`), the message (a template: `%s` filled in) and a
hint. A rule that is not in the catalog does not exist. The rules of the
study review (the report list, the files, the data, the ARD run) are
tflplanner's own catalog.

## Usage

``` r
tfl_review_rules()
```

## Value

A data frame: `rule`, `level`, `area`, `needs`, `checked_by`, `message`,
`hint`.

## See also

[`tfl_review_spec()`](https://ichirio.github.io/tflspec/reference/tfl_review_spec.md)

## Examples

``` r
r <- tfl_review_rules()
r[r$checked_by == "tflspec", c("rule", "level", "area", "needs")]
#>      rule level      area   needs
#> 1     S01 error      spec    spec
#> 2     C01 check codelists    spec
#> 3     A06 check       ard    spec
#> 4     A08 check       ard catalog
#> 5     A15 error       ard    spec
#> 6     T01 check     table    spec
#> 7     T02 check     table    spec
#> 8     T03 check     table catalog
#> 9     T04 check     table    spec
#> 10    T09  hand     table    spec
#> 11    T10  hand     table    spec
#> 12    L01  hand   listing    spec
#> 13 review check      spec    spec
#> 14    U01 error   program    spec
#> 15    U02 error   program    spec
#> 16    U03 error   program    spec
#> 17    U04 check   program    spec
#> 18    U05 error   program    spec
```
