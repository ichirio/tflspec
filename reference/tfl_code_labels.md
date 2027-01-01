# A variable's labels in the report's code list, for a figure

The text a figure shows for each value of a variable: its label in the
report's code list of that variable, the list the program's head defines
as `cl_<variable>` (`cl_trt01a <- c(A = "Drug X", P = "Control")`). A
value the list does not have, and every value of a variable with no
list, is shown as it is. The data, the models and the ARD keep the codes
(their order is the list's, set_levels()); the values a report gives by
group (colours, shapes, line types) are keyed by the code or by the
label (tfl_group_keys()): only the drawing shows the labels, as a
table's plan_labels() does. The series templates' figures give it to
their scales' `labels`.

## Usage

``` r
tfl_code_labels(var, codelist = NULL, env = parent.frame())
```

## Arguments

- var:

  The variable's name.

- codelist:

  The code list, each label named by its code; `NULL`: the program's
  `cl_<variable>`, when it has one.

- env:

  Where the program's code lists are: the caller's.

## Value

A function of the values that gives their labels, for a ggplot2 scale's
`labels`.

## Examples

``` r
tfl_code_labels("TRT01A", c(A = "Drug X", P = "Control"))(c("P", "A", "X"))
#> [1] "Control" "Drug X"  "X"      
```
