# Each group's name with its N, for a figure's legend

The labels of a colour, fill or line type scale: each group with its
number of subjects from the report's ARD, `Drug X (N=20)`: the group's
label in the report's code list (tfl_code_labels()), its N by its code.
A group the analysis does not have keeps its label. The series
templates' figures give it to their scales when `legend_n` is `true`.

## Usage

``` r
tfl_legend_n(ard, by, id = "BIGN", codelist = NULL, env = parent.frame())
```

## Arguments

- ard:

  The report's ARD (a data frame with `analysis_id`).

- by:

  The group variable's name, as the ARD has it (`variable`).

- id:

  The analysis of the groups' numbers of subjects (its statistic `n`).

- codelist, env:

  The groups' code list, as tfl_code_labels() takes it.

## Value

A function of the groups' names that gives their labels, for a ggplot2
scale's `labels`.

## Examples

``` r
if (requireNamespace("cards", quietly = TRUE)) {
  ard <- cards::ard_tabulate(data.frame(ARM = c("A", "A", "B")), variables = ARM)
  ard$analysis_id <- "BIGN"
  tfl_legend_n(ard, "ARM")(c("A", "B"))
}
#> [1] "A (N=2)" "B (N=1)"
```
