# Stop when a reference group is not one of the data's groups

A step of a data row's pipe (`then:`) before an analysis that compares
groups against a reference: the data as they are when `ref` is one of
the values of the column `by` (the missing ones aside), else a stop
whose first line says what to do – give the reference group in `ref` –
and names the groups the data have. A `ref` that is left out and one
that no record has give the same stop (data with no record are returned
as they are: the data row's own stop says they are empty). The series
template f_forest_hr puts it on its records; a template with a reference
group of its own can use it as well.

## Usage

``` r
tfl_check_ref(
  data,
  by,
  ref,
  arg = "ref",
  what = "reference group",
  compare = NULL,
  one_other = FALSE
)
```

## Arguments

- data:

  A data frame.

- by:

  The group column's name.

- ref:

  The reference group's value.

- arg:

  The name of the argument that gives the group, as the stop's text
  names it.

- what:

  What the group is, as the stop's text says it ("reference group",
  "comparison group").

- compare:

  The groups compared with `ref` (`NULL`: none given); each must be a
  group of the data and none the reference itself, else the stop names
  the groups.

- one_other:

  `TRUE`: the data are cut to `ref` and the one other group; with more
  than one other group a stop names them (the groups compared go in
  `compare`). `FALSE`: the data are not cut.

## Value

`data`, unchanged (cut with `one_other`).

## Examples

``` r
d <- data.frame(ARM = c("Drug X", "Control"), AVAL = 1:2)
identical(tfl_check_ref(d, "ARM", "Control"), d)
#> [1] TRUE
try(tfl_check_ref(d, "ARM", "Placebo"))
#> Error : Give the reference group in `ref`: the groups of ARM in the data are Drug X, Control.
```
