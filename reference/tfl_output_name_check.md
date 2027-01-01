# Check a report's names: the card rules

The rows
[`tfl_check_spec()`](https://ichirio.github.io/tflspec/reference/tfl_check_spec.md)
gives for a report's names (card rules 5, 7 and 11): a field that names
an object made below it, or (a figure's `wrap_plots` `plots`, an object
argument such as `ggsurvfit`'s `x`) one nothing above makes, an error; a
name given twice in the report, a study dataset's or a function's name,
an error; an object the report names and nothing uses, a note. For a
screen that moves a card or a block: the report as it would be is
checked, and a move that gives an error row is not kept.

## Usage

``` r
tfl_output_name_check(output, study = NULL)
```

## Arguments

- output:

  A report
  ([`tfl_read_output()`](https://ichirio.github.io/tflspec/reference/tfl_read_output.md)).

- study:

  The study
  ([`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md)),
  or `NULL`: its datasets' names are not taken.

## Value

A data frame, the columns of
[`tfl_check_spec()`](https://ichirio.github.io/tflspec/reference/tfl_check_spec.md)'s:
`output_id`, `part`, `item`, `level`, `message`. No row: the names keep
the rules.

## See also

[`tfl_check_spec()`](https://ichirio.github.io/tflspec/reference/tfl_check_spec.md),
[`tfl_output_objects()`](https://ichirio.github.io/tflspec/reference/tfl_output_objects.md)

## Examples

``` r
out <- tfl_output("F-1", "figure", template = NULL, content = list(
  tfl_plot("km", list(tfl_item("ggsurvfit", list(x = "fit")))),
  tfl_item("wrap_plots", list(plots = list("km", "risk")))))
tfl_output_name_check(out)
#>   output_id    part              item level
#> 1       F-1 content   km$ggsurvfit(x) error
#> 2       F-1 content wrap_plots(plots) error
#>                                                                                                                                     message
#> 1 ggsurvfit's x names `fit`, which nothing above the figure's content makes (its data, data steps or analysis items: doc): name one of them
#> 2                                   wrap_plots's plots names `risk`, not a plot of the figure (km): name one of its plots (- name: [items])
#>   rule
#> 1 <NA>
#> 2 <NA>
```
