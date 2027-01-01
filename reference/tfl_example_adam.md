# Example ADaM-like data for trying tflspec

Synthetic oncology data (no real subjects): `ADSL`, `ADTTE` (OS / PFS /
DOR, days), `ADRS` (OVR per visit + BOR) and `ADTR` (best percent change
in sum of diameters; `SDIAM` over time), `ADLOT` (lines of therapy),
`ADAE`, `ADLB` (ALT / AST / BILI) and `ADPC` (concentrations).

## Usage

``` r
tfl_example_adam(n = 40, seed = 1)
```

## Arguments

- n:

  Number of subjects.

- seed:

  Random seed.

## Value

A named list of data frames.

## Examples

``` r
adam <- tfl_example_adam(n = 20)
names(adam)
#> [1] "ADSL"  "ADTTE" "ADRS"  "ADTR"  "ADLOT" "ADAE"  "ADLB"  "ADPC" 
head(adam$ADSL[, 1:6])
#>   STUDYID    USUBJID SUBJID TRT01P TRT01PN FASFL
#> 1   PP-01 PP-01-0001   0001 Drug A       1     Y
#> 2   PP-01 PP-01-0002   0002 Drug B       2     Y
#> 3   PP-01 PP-01-0003   0003 Drug A       1     Y
#> 4   PP-01 PP-01-0004   0004 Drug B       2     Y
#> 5   PP-01 PP-01-0005   0005 Drug A       1     Y
#> 6   PP-01 PP-01-0006   0006 Drug B       2     Y
```
