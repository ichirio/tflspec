# Figure types and styles

The implemented rows of
[`tfl_fig_catalog()`](https://ichirio.github.io/tflspec/reference/tfl_fig_catalog.md):
the types and styles the figure templates draw.

## Usage

``` r
tfl_fig_types()
```

## Value

A data frame: `type`, `style`, `default`, `description`.

## Examples

``` r
head(tfl_fig_types())
#>        type      style default
#> 1        km risk_table    TRUE
#> 2        km     simple   FALSE
#> 3        km         ci   FALSE
#> 4        km single_arm   FALSE
#> 5 waterfall   response    TRUE
#> 6 waterfall      plain   FALSE
#>                                                                            description
#> 1               KM curves by group + censor marks + median line + number at risk panel
#> 2                                                    KM curves by group + censor marks
#> 3          KM curves by group + confidence bands + censor marks + number at risk panel
#> 4          One KM curve (no group) + censor marks + median line + number at risk panel
#> 5 Best % change bars coloured by best overall response + +20% / -30% lines with labels
#> 6                     Best % change bars in one colour + +20% / -30% lines with labels
```
