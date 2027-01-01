# A SPEC's formats, checked once, as the ARD or plan_digits() writes them

A SPEC says the digits of a table's numbers in one map, `formats`,
whichever way the template formats them: the ARD's formats (cards'
`fmt_fun`, the ARD's `stat_fmt`) or the table's
[`rtfreporter::plan_digits()`](https://ichirio.github.io/rtfreporter/reference/plan_digits.html).
`tfl_formats()` checks the map once and writes it as that way takes it;
the YAML stays the map.

## Usage

``` r
tfl_formats(formats, route = c("ard", "plan_digits"), by = NULL)
```

## Arguments

- formats:

  The map (a named list, as YAML reads it), or the analyses sheet's
  text. `NULL`, an empty map or an empty cell (`NA`, `""`): none.

- route:

  `"ard"` (default): the analysis's `formats` text, as the ARD
  definition's `analyses` sheet holds it
  (`N=0 | mean=1 | AGE:sd=2 | PARAMCD:AUCLST:mean=2`: a nested key
  `PARAMCD:<value>:<statistic>`, a flat one `<variable>:<statistic>`,
  the same form both ways). `"plan_digits"`: the arguments of
  `plan_digits()`.

- by:

  The analysis's `by` (names), for `route = "plan_digits"`: whether a
  nested key is a parameter's (`by` has PARAMCD) or a variable's. The
  ARD route does not read it: the ARD program decides by the analysis's
  own `by`.

## Value

`route = "ard"`: one text, `NA` for none. `route = "plan_digits"`: a
named list, `continuous` the statistics' formats, `PARAMCD` the
parameters' (a list by PARAMCD value) and a variable's own under its
name; an empty list for none.

## Details

The map's keys:

- a statistic (`N: 0`, `mean: 1`, `sd: 2`): its format everywhere;

- `variable:statistic` (a flat key, `"AGE:sd": 2`): that analysis
  variable's own, always;

- a name whose value is a map of its own (a nested key,
  `AUCLST: {mean: 2}`): a parameter's own, that PARAMCD value's, when
  the analysis's `by` has PARAMCD; else the variable's own, the same as
  `"AUCLST:mean": 2`.

An exception wins over the statistic's format for that statistic only.

A format is a number of decimals (`1`), a number of significant digits
(`4s`), or one only the ARD reads: `xx.x`, `xx.x%` (a proportion as a
percent), `xx.x*1000` (times 1000) or `pvalue` (`<0.001`, else 3
decimals). In the ARD a parameter's own format is a step after the
format step,
`cards::update_ard_fmt_fun(stat_names = "mean", fmt_fun = 2L, filter = sapply(group2_level, as.character) %in% "AUCLST")`
(its group the place of PARAMCD in `by`), and `4s` is
`function(x) dplyr::na_if(rtfreporter::fmt_signif(x, 4L), "")`, the rule
a table's `{mean:.4s}` prints by. An analysis inside `ard_stack()`,
`ard_strata()` or `ard_pairwise()` takes no parameter's own formats.

## Examples

``` r
f <- list(N = 0, mean = 1, "AGE:sd" = 2, AUCLST = list(mean = 2, sd = "4s"))
tfl_formats(f)
#> [1] "N=0 | mean=1 | AGE:sd=2 | PARAMCD:AUCLST:mean=2 | PARAMCD:AUCLST:sd=4s"
tfl_formats(f, "plan_digits", by = c("TRT01A", "PARAMCD"))
#> $continuous
#> $continuous$N
#> [1] 0
#> 
#> $continuous$mean
#> [1] 1
#> 
#> 
#> $AGE
#> $AGE$sd
#> [1] 2
#> 
#> 
#> $PARAMCD
#> $PARAMCD$AUCLST
#> $PARAMCD$AUCLST$mean
#> [1] 2
#> 
#> $PARAMCD$AUCLST$sd
#> [1] "4s"
#> 
#> 
#> 
```
