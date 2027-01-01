# Colour palette presets

Named palettes (e.g. `response`) are matched to data values by name;
unnamed palettes are assigned to values in order.

## Usage

``` r
tfl_fig_palettes()
```

## Value

A named list of character vectors.

## Examples

``` r
palettes <- tfl_fig_palettes()
names(palettes)
#> [1] "treatment"           "response"            "response_assessment"
#> [4] "response_light"      "okabe_ito"           "grey"               
# The arms take these colours in order
palettes$treatment
#> [1] "#0072B2" "#D55E00" "#009E73" "#CC79A7" "#E69F00" "#56B4E9"
palettes$response[c("CR", "PR")]
#>        CR        PR 
#> "#008000" "#0000FF" 
```
