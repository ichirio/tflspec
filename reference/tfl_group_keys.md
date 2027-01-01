# The groups a figure's `colours`, `shapes` or `linetypes` name, by their values

A figure's `colours`, `shapes` and `linetypes` give a value for each of
the groups; the key of a group is its value in the data or its label in
the report's code list (`cl_<variable>`), as the legend shows it. This
gives the values keyed by the groups' values, for a ggplot2 manual
scale. Where a text is one group's value and another's label, the value
wins. A key of a group the code list has but this report's data has not
is let through (a study writes its colours once for all its reports). A
key that is neither stops, naming the groups. A group with no key,
beside one that has a key, looks as it does when nothing is given
(`rest`). Values with no names at all are let through as they are (they
go by the order of the groups, as ever); of a partly named `x` only the
names there are translated and checked.

## Usage

``` r
tfl_group_keys(
  x = NULL,
  groups,
  var = NULL,
  arg = "colours",
  codelist = NULL,
  env = parent.frame(),
  fill = FALSE,
  rest = NULL
)
```

## Arguments

- x:

  The values, each named by a key (a named vector or list); `NULL` for
  none.

- groups:

  The groups' values in the data (a vector, a factor's levels are its
  values).

- var:

  The group variable's name.

- arg:

  The argument's name, for the message.

- codelist, env:

  The groups' code list, as tfl_code_labels() takes it.

- fill:

  `TRUE` for a fill scale: a value's `fill`, else its `colour`.

- rest:

  What a group with no value of its own gets where another group has
  one, in the groups' order (repeated); `NULL`: what a scale draws with
  nothing given – the figure style's treatment colours (by the group's
  name where the palette names them), a dot, a solid line.

  A code list's values may carry `colour`, `fill`, `shape` and
  `linetype` (`{value: Placebo, colour: "#7F7F7F"}`); a figure's program
  holds them as `cl_<variable>_colour` and so on, which are read here
  (from `env`). A group's value is then taken from `x`, else from the
  code list, else from `rest`.

## Value

`x` with its names made the groups' values, one value for each group of
the data; `x` as it is where its values have no names.

## Examples

``` r
tfl_group_keys(c(`Drug X` = "red"), c("A", "B"), "TRT01A",
               codelist = c(A = "Drug X", B = "Control"))
#>         A         B 
#>     "red" "#D55E00" 
```
