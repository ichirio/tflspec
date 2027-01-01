# An empty ARD spec

The five sheets with their columns and no rows, and the `study` key a
new spec starts with: `id` (the subject key). The ARD's place is fixed
(each report's `output/ard/report/<id>.rds`, a run's collected
`output/ard/ard.rds`), so no key names it.

## Usage

``` r
tfl_ard_spec_template()
```

## Value

A list of data frames: `study`, `datasets`, `populations`,
`analysis_data`, `analyses`.

## Examples

``` r
tpl <- tfl_ard_spec_template()
names(tpl)
#>  [1] "study"         "datasets"      "populations"   "records"      
#>  [5] "objects"       "groups"        "analysis_data" "analyses"     
#>  [9] "conditions"    "ards"         
tpl$analyses
#>  [1] output_id     analysis_id   parent        label         method       
#>  [6] data          dataset       records       population_id where        
#> [11] by            overall       strata        groups        variables    
#> [16] optional      statistics    denominator   formats       args         
#> [21] post          code          purpose       reason        type         
#> [26] params        derive        levels        missing_row   missing_label
#> [31] missing_under analysis_per  name          from         
#> <0 rows> (or 0-length row.names)
```
