# The points of a scatter plot, a subject each

The data of the template `f_scatter_ref`: the records (one a subject, or
one a subject in each panel when `facet` is given) checked and made
ready to draw. It stops, naming the first subject, when a subject has
more than one record. A record with no `x` or no `y` value is left out,
and on a log axis a record whose value is 0 or less; each is counted in
a message that gives the number of subjects (with `facet`, of subjects
in a panel). The group variable `by` is made a factor in the order of
the report's code list (`cl_<by>`), else the order it has in the data.

## Usage

``` r
tfl_scatter_points(
  data,
  x,
  y,
  by = NULL,
  facet = NULL,
  log_x = FALSE,
  log_y = FALSE,
  id = "USUBJID",
  env = parent.frame()
)
```

## Arguments

- data:

  The records, a data frame with the subject variable.

- x, y:

  The names of the variables on the x and the y axis.

- by:

  The name of the group variable; `NULL` for none.

- facet:

  The name of the panels' variable; `NULL` for none.

- log_x, log_y:

  Whether the axis is a log axis.

- id:

  The name of the subject variable.

- env:

  Where the program's code lists are: the caller's.

## Value

A data frame: the records that are drawn, with `by` a factor.

## Examples

``` r
d <- data.frame(USUBJID = c("S1", "S2", "S3"), ARM = c("A", "B", "A"),
                BASE = c(1, 2, NA), AVAL = c(2, 3, 4))
tfl_scatter_points(d, "BASE", "AVAL", by = "ARM")
#> 1 subject left out of the figure: no value of BASE or AVAL.
#>   USUBJID ARM BASE AVAL
#> 1      S1   A    1    2
#> 2      S2   B    2    3
```
