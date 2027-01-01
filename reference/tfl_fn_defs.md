# The definitions of the functions a card calls

One row a function a process card can call: the join that puts it after
the card above it (`|>` or ggplot2's `+`), the argument the pipe fills,
and the kind of object it gives. The screen (tflplanner) reads it to
show or lock a call's first argument and to draw the join; the program
writer, to write the call. The page step's functions (`rtf_*`) are not
in it: the page keeps its own screen.

## Usage

``` r
tfl_fn_defs(step = NULL)
```

## Arguments

- step:

  `NULL` for every row, or one step: `"data"`, `"analysis"` or
  `"content"`. Another stops, naming the steps.

## Value

A data frame, one row a function, in the order data, analysis, content
(the schema's order within a step). The columns:

- fn:

  the function's name, without its package.

- step:

  `data`, `analysis` or `content`.

- label_en, label_ja:

  its label, from the schema entry's `label: {en: , ja: }` (an analysis
  method's catalog label); `NA` when there is none.

- join:

  `|>` or `+`: how the call follows the one above it.

- first_arg_name:

  the argument the pipe fills (the field a call with From does not
  show); `NA` for `+`.

- returns:

  what it gives, one of `data`, `ard`, `model`, `value`, `object`,
  `plot`, `plan`, `content`, `doc`, `unknown`.

## Details

The rows: every function of the schema (`inst/spec/schema.yml`) but
`rtf_*` – the `plan_*()` functions, `table_plan()`, the figure's plots,
layers, scales and the rest –, the data row (`fn = "data_row"`), and
each analysis method of the core series' catalog
([`tfl_ard_methods()`](https://ichirio.github.io/tflspec/reference/tfl_ard_methods.md))
by the function its code calls
([`cards::ard_summary`](https://pharmaverse.github.io/cards/reference/ard_summary.html)
is `"ard_summary"`).

The values come from rules, so few are written by hand: a function of
`cards` or `cardx` is the analysis step, the rest content; a figure's
function of a kind other than `plot` (a layer, a scale, a theme ...) is
joined with `+`, every other with `|>`; `first_arg_name` is the R
function's first formal; `plan_*()` and `table_plan()` give a `plan`, a
plot and a `+` layer a `plot`, an analysis method an `ard`. A schema
entry's own `join:`, `first_arg_name:` or `returns:` wins; an unknown
`join` or `returns` word stops, naming the words.

## See also

[`tfl_object_defs()`](https://ichirio.github.io/tflspec/reference/tfl_object_defs.md)
(the objects a step holds),
[`tfl_arg_defs()`](https://ichirio.github.io/tflspec/reference/tfl_arg_defs.md)
(a card's arguments; its attribute `"fn"` is the function's row here).

## Examples

``` r
d <- tfl_fn_defs()
d[d$fn %in% c("data_row", "ard_summary", "table_plan", "plan_cells", "ggplot",
              "geom_line", "labs"), ]
#>              fn     step                label_en           label_ja join
#> 1      data_row     data                Data row               <NA>   |>
#> 2   ard_summary analysis      Summary statistics               <NA>   |>
#> 54   table_plan  content         Table structure       Table の構造   |>
#> 62   plan_cells  content Statistics in the cells セルに入れる統計量   |>
#> 88       ggplot  content           Standard plot          Plot 作成   |>
#> 94    geom_line  content                   Lines                 線    +
#> 144        labs  content                  Labels             ラベル    +
#>     first_arg_name returns
#> 1             from    data
#> 2             data     ard
#> 54               x    plan
#> 62           .plan    plan
#> 88            data    plot
#> 94            <NA>    plot
#> 144           <NA>    plot
head(tfl_fn_defs("analysis"))
#>                       fn     step                      label_en label_ja join
#> 1            ard_summary analysis            Summary statistics     <NA>   |>
#> 2           ard_tabulate analysis           Counts and percents     <NA>   |>
#> 3     ard_tabulate_value analysis            Count of one level     <NA>   |>
#> 4       ard_hierarchical analysis                          <NA>     <NA>   |>
#> 5 ard_stack_hierarchical analysis Nested counts (e.g. SOC / PT)     <NA>   |>
#> 6 continuous_summary_fns analysis                          <NA>     <NA>   |>
#>   first_arg_name returns
#> 1           data     ard
#> 2           data     ard
#> 3           data     ard
#> 4           data     ard
#> 5           data     ard
#> 6      summaries unknown
```
