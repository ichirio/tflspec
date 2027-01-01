# Oncology sample study XYZ-ONC-01: laboratory (ADLB)

Six laboratory parameters of the simulated study XYZ-ONC-01 (see
[adsl](https://ichirio.github.io/tflspec/reference/adsl.md)) on day 1 of
each cycle (cycle 1 is the baseline): ALT, AST, bilirubin, haemoglobin,
neutrophils, platelets, with normal ranges and CTCAE grades for shift
tables. Each subject's worst post-baseline record of a parameter is a
row of its own as well, `AVISIT` `"WORST POST-BASELINE"` (`AVISITN` 99):
a copy of the record with the highest grade (the earliest of equal
grades), `ONTRTFL` blank.

## Usage

``` r
adlb
```

## Format

`adlb`: a data frame, one row per subject, parameter and visit, with the
subject keys (as in
[adex](https://ichirio.github.io/tflspec/reference/adex.md)) and

- PARAMCD, PARAM, PARCAT1:

  `ALT`, `AST`, `BILI`, `HGB`, `NEUT`, `PLAT`; chemistry or haematology

- AVISIT, AVISITN, ADT, ADY:

  visit, date, study day

- AVAL, BASE, CHG, PCHG:

  value, baseline, change, percent change

- ANRLO, ANRHI, ANRIND, BNRIND:

  normal range and indicator (and at baseline)

- ATOXGR, BTOXGR:

  CTCAE grade (and at baseline)

- ATOXGRL, ATOXGRH, BTOXGRL, BTOXGRH:

  the grade in each direction, low and high (and at baseline),
  fictional: ALT, AST and bilirubin graded high, haemoglobin,
  neutrophils and platelets low, `NA` in the other direction

- ABLFL, ONTRTFL:

  baseline and on-treatment record flags

## Source

Simulated by `data-raw/gen_onco.R` in the package's source, seed
20261016; not real patient data.

## See also

Other oncology sample data:
[`adae`](https://ichirio.github.io/tflspec/reference/adae.md),
[`adex`](https://ichirio.github.io/tflspec/reference/adex.md),
[`adrs`](https://ichirio.github.io/tflspec/reference/adrs.md),
[`adsl`](https://ichirio.github.io/tflspec/reference/adsl.md),
[`adtr`](https://ichirio.github.io/tflspec/reference/adtr.md),
[`adtte`](https://ichirio.github.io/tflspec/reference/adtte.md),
[`advs`](https://ichirio.github.io/tflspec/reference/advs.md)

## Examples

``` r
# ALT shift table: baseline grade by worst grade after baseline
worst <- adlb[adlb$PARAMCD == "ALT" &
                adlb$AVISIT == "WORST POST-BASELINE", ]
table(baseline = worst$BTOXGR, worst = worst$ATOXGR)
#>         worst
#> baseline  0  1  2  3
#>        0 96 30  7  4
#>        1  0 11  2  0
```
