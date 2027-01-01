# Read and write the ARD methods and statistics part files

The ARD methods
([`tfl_ard_methods()`](https://ichirio.github.io/tflspec/reference/tfl_ard_methods.md))
and the ARD statistics
([`tfl_ard_statistics()`](https://ichirio.github.io/tflspec/reference/tfl_ard_statistics.md))
are part SPECs: one YAML file each, `ard_methods.yml` and
`ard_statistics.yml`. A file holds the SPEC's `spec_version` and the
rows as records, a row's keys the columns of the data frame (a blank
cell is left out):

## Usage

``` r
tfl_read_ard_methods(file)

tfl_read_ard_statistics(file)

tfl_write_ard_methods(x, file)

tfl_write_ard_statistics(x, file)
```

## Arguments

- file:

  The part file (`ard_methods.yml`, `ard_statistics.yml`).

- x:

  The rows: a data frame of the part's columns (as
  [`tfl_ard_methods()`](https://ichirio.github.io/tflspec/reference/tfl_ard_methods.md)
  /
  [`tfl_ard_statistics()`](https://ichirio.github.io/tflspec/reference/tfl_ard_statistics.md)
  give them).

## Value

`tfl_read_ard_methods()`, `tfl_read_ard_statistics()`: a data frame, the
columns of
[`tfl_ard_methods()`](https://ichirio.github.io/tflspec/reference/tfl_ard_methods.md)
/
[`tfl_ard_statistics()`](https://ichirio.github.io/tflspec/reference/tfl_ard_statistics.md).
The writers: `file`, invisibly.

## Details

    spec_version: 3
    methods:
      - method: continuous
        label: Summary statistics
        call: cards::ard_summary
        kind: continuous
        note: summary statistics of numeric variables

(`statistics:` for `ard_statistics.yml`.) The reader gives the data
frame
[`tfl_ard_methods()`](https://ichirio.github.io/tflspec/reference/tfl_ard_methods.md)
/
[`tfl_ard_statistics()`](https://ichirio.github.io/tflspec/reference/tfl_ard_statistics.md)
give, and checks the file: its `spec_version` (none stops: write the one
this tflspec reads), the keys a row takes (a closed list), the ones it
must give (a method's `method`, `call` and `kind`; a statistic's
`statistic` and `kind`), each `method` once (a `statistic` once a
`kind`), each `kind` one of the part's, and each `fun` the text of one
function: a `function(...)` or a function's name
([`stats::var`](https://rdrr.io/r/stats/cor.html)), read and never run.

A file is given where a catalog is taken – `statistics =` and
`methods =` of
[`tfl_ard_spec()`](https://ichirio.github.io/tflspec/reference/tfl_ard_spec.md),
[`tfl_ard_code()`](https://ichirio.github.io/tflspec/reference/tfl_ard_code.md),
[`tfl_build_ard()`](https://ichirio.github.io/tflspec/reference/tfl_build_ard.md),
and `standards$ard_statistics` / `standards$ard_methods` of the program
makers
([`tfl_ard_program()`](https://ichirio.github.io/tflspec/reference/tfl_ard_program.md),
[`tfl_setup_program()`](https://ichirio.github.io/tflspec/reference/tfl_setup_program.md))
– as its path, in place of the data frame. The file is the whole part: a
one-row methods file gives one method, never merged with another.

The core series `tflspec_v1` has both beside its `series.yml` (the
standards are the series', none is tflspec's):
`file.path(tfl_series_dir("tflspec_v1"), "ard_methods.yml")`.

## Examples

``` r
f <- tempfile(fileext = ".yml")
m <- tfl_ard_methods()
tfl_write_ard_methods(m[m$method %in% c("continuous", "categorical"), ], f)
tfl_read_ard_methods(f)[, c("method", "call", "kind")]
#>        method                call        kind
#> 1  continuous  cards::ard_summary  continuous
#> 2 categorical cards::ard_tabulate categorical

s <- tfl_read_ard_statistics(
  file.path(tfl_series_dir("tflspec_v1"), "ard_statistics.yml"))
head(s[, c("statistic", "kind", "fmt")])
#>   statistic       kind   fmt
#> 1         N continuous    xx
#> 2      mean continuous  xx.x
#> 3        sd continuous xx.xx
#> 4    median continuous  xx.x
#> 5       p25 continuous  xx.x
#> 6       p75 continuous  xx.x
```
