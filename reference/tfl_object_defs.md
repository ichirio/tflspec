# The definitions of the objects a step holds

One row a kind of object an object card of a step holds: its default
name, whether the name can be changed, the pattern a name must match,
and whether it is the step's result (the object the next step reads).
The page step has no object cards (it keeps its own screen).

## Usage

``` r
tfl_object_defs(step = NULL)
```

## Arguments

- step:

  `NULL` for every row, or one step: `"data"`, `"analysis"` or
  `"content"`. Another stops, naming the steps.

## Value

A data frame, one row a kind of object. The columns:

- step:

  `data`, `analysis` or `content`.

- default_name:

  the default name, a pattern whose `{...}` are filled in (`{dataset}`,
  `{id}`, `{kind}`, `{n}`).

- fixed:

  `TRUE` when the name cannot be changed (none can).

- pattern:

  the regular expression a name matches.

- final:

  `TRUE` for the step's result.

## Details

The rows:

- data, a data row: `{dataset}_sub` (the dataset's name in lower case;
  `_sub2`, `_sub3` ... when the name is taken).

- analysis, an analysis item: `.ard_{id}`.

- analysis, the result: `ard`.

- content, a table's or a listing's result: `plan`.

- content, a figure's result: `content`.

- each step, a new object: `{kind}_{n}`, `{kind}` the kind of object its
  last call gives (`plot_1`), `obj` when it is not known (`obj_1`).

Every name can be changed, the results' too: a default is a default
only. A name matches `pattern` and is not one of R's reserved words
(`make.names(name) == name`).

## See also

[`tfl_fn_defs()`](https://ichirio.github.io/tflspec/reference/tfl_fn_defs.md)
(the functions a process card calls).

## Examples

``` r
tfl_object_defs()
#>       step  default_name fixed                   pattern final
#> 1     data {dataset}_sub FALSE ^[.A-Za-z][A-Za-z0-9._]*$ FALSE
#> 2     data    {kind}_{n} FALSE ^[.A-Za-z][A-Za-z0-9._]*$ FALSE
#> 3 analysis     .ard_{id} FALSE ^[.A-Za-z][A-Za-z0-9._]*$ FALSE
#> 4 analysis           ard FALSE ^[.A-Za-z][A-Za-z0-9._]*$  TRUE
#> 5 analysis    {kind}_{n} FALSE ^[.A-Za-z][A-Za-z0-9._]*$ FALSE
#> 6  content          plan FALSE ^[.A-Za-z][A-Za-z0-9._]*$  TRUE
#> 7  content       content FALSE ^[.A-Za-z][A-Za-z0-9._]*$  TRUE
#> 8  content    {kind}_{n} FALSE ^[.A-Za-z][A-Za-z0-9._]*$ FALSE
tfl_object_defs("analysis")
#>       step default_name fixed                   pattern final
#> 1 analysis    .ard_{id} FALSE ^[.A-Za-z][A-Za-z0-9._]*$ FALSE
#> 2 analysis          ard FALSE ^[.A-Za-z][A-Za-z0-9._]*$  TRUE
#> 3 analysis   {kind}_{n} FALSE ^[.A-Za-z][A-Za-z0-9._]*$ FALSE
```
