# A ggplot2 program as a figure's content

Reads the R program of a figure – the way it is written without tflspec
– into a figure report's `content:` items and its data part. Where
[`tfl_args_from_r()`](https://ichirio.github.io/tflspec/reference/tfl_args_to_r.md)
reads one call, this reads the program:

## Usage

``` r
tfl_fig_content_from_r(code)
```

## Arguments

- code:

  The program: R code, a character vector (its lines) or a file's path
  (`.R`).

## Value

A list: `data` (the report's data rows: one row of `code:`, the
program's data lines, named for the object they make last; none when
every line is the plot's), `content` (the items, the image's last) and
the attributes `objects` (the names read in place, a character vector)
and `problems`
([`tfl_schema_check()`](https://ichirio.github.io/tflspec/reference/tfl_schema_check.md)'s
of every item, with the column `item`, its position in the content).

## Details

- **The objects it makes of constants and uses in the plot** are read in
  place of their names, so each item is typed as if the value had been
  written there: `pd <- position_dodge(0.3)` then
  `geom_line(position = pd)` is
  `position: {fn: position_dodge, args: {width: 0.3}}`;
  `cols <- c(Placebo = "grey40", Drug = "#1F78B4")` then
  `scale_colour_manual(values = cols)` is the map of colours; a theme of
  the study's
  (`my_theme <- theme_bw(base_size = 9) + theme(legend.position = "bottom")`,
  then `+ my_theme`) is its terms. A value of constants is built of
  constants and ggplot2's, scales', grid's, RColorBrewer's and
  viridisLite's functions and base R's that build values
  ([`c()`](https://rdrr.io/r/base/c.html),
  [`setNames()`](https://rdrr.io/r/stats/setNames.html),
  [`seq()`](https://rdrr.io/r/base/seq.html),
  [`paste0()`](https://rdrr.io/r/base/paste.html), `unit()`, arithmetic
  ...); `aes()`, `vars()` and a formula are too. A name inside `aes()`
  is a column, never an object.

- **The plot**: a `+` chain from `ggplot()` (or `ggsurvfit()`,
  `ggcuminc()`), bare or assigned, built in steps too
  (`p <- p + geom_point()`). The plot printed or saved last is the
  figure; with several plots arranged by patchwork (`p_km / p_risk`,
  `p1 | p2`, `wrap_plots(p1, p2, ncol = 1)`,
  `+ plot_layout(heights = c(3, 1))`) each is a
  [`tfl_plot()`](https://ichirio.github.io/tflspec/reference/tfl_plot.md)
  named as in the program (without `p_`), then `wrap_plots`.
  `theme_set(theme_bw())` before a plot is the plot's theme, its first
  term.

- **The data piped into the plot**
  (`adlb %>% filter(PARAMCD == "ALT") %>% ggplot(aes(...))`, the native
  `|>`, magrittr's `.`) or computed in `ggplot()`'s own `data` (or
  `ggsurvfit()`'s fit) is an object of the data part, `plot_data`
  (`p_data` for a plot `p`, `plot_fit` for a fit), so the item names it.
  A layer's data that is a part of the plot's (`km[km$censored, ]`,
  `subset(km, censored)`, `km %>% filter(censored)`,
  `. %>% filter(censored)`) is its formula, `~ subset(.x, censored)`;
  any other computed there is an object of the data part too.

- **Terms as ggplot2 adds them**: a list of terms
  (`+ list(geom_hline(...), theme_bw())`, or an object of them),
  `+ NULL`, [`{ }`](https://rdrr.io/r/base/Paren.html), and
  `if (flag) term` or a step `if (flag) p <- p + term` whose flag is a
  constant of the program (`show_ci <- TRUE`) – the branch it takes. A
  condition of the data stays R. `theme_update()` after `theme_set()` is
  the plot's theme with those settings, and `ggplot2::` before a call is
  dropped (the figure's code attaches ggplot2).

- **A plot function of the program**
  (`lab_plot <- function(data, param, ylab = "Value") { ... ggplot() ... }`):
  each call (`lab_plot(adlb, "ALT")`, also inside
  [`print()`](https://rdrr.io/r/base/print.html), `ggsave()` or a
  patchwork arrangement) is read as the lines the function runs, its
  arguments (or defaults) in place of its formals. Its local objects are
  named for the call (`d` of `lab_plot(adlb, "ALT")` is `d_alt`), so two
  calls keep their data apart; inside `aes()` / `vars()` a column named
  by an argument (`.data[[yvar]]`, `!!sym(yvar)`, `{{ y }}`) is the
  column, and `...` is the arguments given there. A call inside a loop
  (`for`, [`lapply()`](https://rdrr.io/r/base/lapply.html),
  [`purrr::map()`](https://purrr.tidyverse.org/reference/map.html)) is
  left to the data part, the function's definition with it. `p %+% ast`
  is `p` with that data, and `last_plot()` the plot made last.

- **`ggsave()`**'s width, height (in its `units`), dpi and file are the
  `rtfplot` item's (`render_width`, `render_height`, `render_dpi`,
  `format`, `file`).

- **Every other line** (reading and deriving the data, an object of the
  data's) is the data part: one data row of `code:`, in the program's
  order. [`library()`](https://rdrr.io/r/base/library.html) /
  [`require()`](https://rdrr.io/r/base/library.html) and
  [`print()`](https://rdrr.io/r/base/print.html) are left out.

The calls are read as
[`tfl_args_from_r()`](https://ichirio.github.io/tflspec/reference/tfl_args_to_r.md)
reads them, ggplot2's spellings of before 3.4 / 3.5 as 4.0 writes them.

## Examples

``` r
code <- c(
  'pd <- position_dodge(width = 0.3)',
  'cols <- c(Placebo = "grey40", Drug = "#1F78B4")',
  'p <- ggplot(adlb_mean, aes(AVISITN, mean, colour = TRTA)) +',
  '  geom_line(position = pd) +',
  '  geom_errorbar(aes(ymin = mean - se, ymax = mean + se), width = 0.2, position = pd)',
  'p <- p + scale_colour_manual(values = cols) + theme_bw()',
  'ggsave("f_lab_mean.png", p, width = 16, height = 10, units = "cm", dpi = 300)')
x <- tfl_fig_content_from_r(code)
vapply(x$content, function(it) it$fn, "")
#> [1] "ggplot"              "geom_line"           "geom_errorbar"      
#> [4] "scale_colour_manual" "theme_bw"            "rtfplot"            
x$content[[2]]$args$position
#> $fn
#> [1] "position_dodge"
#> 
#> $package
#> NULL
#> 
#> $args
#> $args$width
#> [1] 0.3
#> 
#> 
#> attr(,"class")
#> [1] "tfl_call"
```
