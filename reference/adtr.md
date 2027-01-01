# Oncology sample study XYZ-ONC-01: tumour sizes (ADTR)

The sum of diameters of target lesions of the simulated study XYZ-ONC-01
(see [adsl](https://ichirio.github.io/tflspec/reference/adsl.md)) at
baseline (at randomisation) and at each assessment, every 6 weeks until
progression, death or the cut-off: the data of a waterfall or spider
plot. The best response in
[adrs](https://ichirio.github.io/tflspec/reference/adrs.md) is the
confirmed one, so a subject with SD can have a sum 30% or more below
baseline once. A progression can come by a new lesion, which no dataset
lists, at any sum.

## Usage

``` r
adtr
```

## Format

`adtr`: a data frame with the subject keys (as in
[adrs](https://ichirio.github.io/tflspec/reference/adrs.md)) and

- PARAMCD, PARAM:

  `SUMDIAM`

- AVISIT, AVISITN, ADT, ADY:

  visit, date, study day

- AVAL, BASE, CHG, PCHG:

  sum of diameters (mm), baseline, change, percent change

- NADIR:

  the smallest sum before this assessment

- ABLFL, ANL01FL:

  baseline and analysis flags

## Source

Simulated by `data-raw/gen_onco.R` in the package's source, seed
20261016; not real patient data.

## See also

Other oncology sample data:
[`adae`](https://ichirio.github.io/tflspec/reference/adae.md),
[`adex`](https://ichirio.github.io/tflspec/reference/adex.md),
[`adlb`](https://ichirio.github.io/tflspec/reference/adlb.md),
[`adrs`](https://ichirio.github.io/tflspec/reference/adrs.md),
[`adsl`](https://ichirio.github.io/tflspec/reference/adsl.md),
[`adtte`](https://ichirio.github.io/tflspec/reference/adtte.md),
[`advs`](https://ichirio.github.io/tflspec/reference/advs.md)

## Examples

``` r
# each subject's best percent change from baseline (a waterfall plot's bars)
post <- adtr[!adtr$ABLFL %in% "Y" & !is.na(adtr$PCHG), ]
best <- aggregate(PCHG ~ USUBJID + TRT01P, data = post, FUN = min)
table(best$TRT01P, shrunk_30_percent = best$PCHG <= -30)
#>          shrunk_30_percent
#>           FALSE TRUE
#>   Drug X     41   38
#>   Control    60   18
```
