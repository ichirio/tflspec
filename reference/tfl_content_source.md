# What a report's content reads

Whether a report's content reads its ARD or records – a data row: a
listing's records, a records table's rows, a figure's data rows.

## Usage

``` r
tfl_content_source(output)
```

## Arguments

- output:

  A report
  ([`tfl_output()`](https://ichirio.github.io/tflspec/reference/tfl_r.md)).

## Value

A list: `kind` (`"ard"` or `"records"`) and `data` (the object it reads:
the ARD's name, or the data row's id; `NA` when not known).

## Examples

``` r
o <- tfl_output("L-1", "listing", template = NULL,
                data = list(source = "dataset", data = "adae_sub"),
                ard = list(analysis_data = list(list(id = "adae_sub", from = "ADAE"))))
tfl_content_source(o)
#> $kind
#> [1] "records"
#> 
#> $data
#> [1] "adae_sub"
#> 
```
