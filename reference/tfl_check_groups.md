# Stop when the data have fewer groups than an analysis needs

A step of a data row's pipe (`then:`) before analyses that compare
groups – a hazard ratio, a log-rank test: the data as they are when the
column `by` has at least `min` groups (its values found in the data,
missing ones aside), else a stop that says why the groups are needed.
The series template f_km puts it on its records when its summary asks
for a comparison.

## Usage

``` r
tfl_check_groups(data, by, min = 2, why = NULL)
```

## Arguments

- data:

  A data frame.

- by:

  The group column's name.

- min:

  The fewest groups the analyses need.

- why:

  What needs them, and what to do instead: the stop's last sentence.

## Value

`data`, unchanged.

## Examples

``` r
d <- data.frame(ARM = c("A", "B"), AVAL = 1:2)
identical(tfl_check_groups(d, "ARM"), d)
#> [1] TRUE
try(tfl_check_groups(d[1, ], "ARM", why = "Take hr out of summary_stats."))
#> Error : tfl_check_groups(): the data have 1 group of ARM (A); 2 or more are needed. Take hr out of summary_stats.
```
