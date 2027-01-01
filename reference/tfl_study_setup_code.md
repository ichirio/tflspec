# The lines of the study's setup file that tflspec owns

A study's setup file (tflplanner's `programs/study_setup.R`) is sourced
by every ARD and report program. This gives the lines tflspec writes in
it, two parts:

## Usage

``` r
tfl_study_setup_code(study)
```

## Arguments

- study:

  The study: what
  [`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md)
  gives, or a table / report spec of the sheets (its `study` sheet's
  `rounding`, its `datasets` sheet).

## Value

A character vector, one element per line: the rounding's
[`options()`](https://rdrr.io/r/base/options.html) first (`r` when the
study says none). With a dataset, the first line says the study's
`adam_levels`.

## Details

- the study's rounding (`spec/options.yml` `rounding:`; see
  [`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md))
  as one [`options()`](https://rdrr.io/r/base/options.html) call,
  `rtfreporter.rounding` and `cards.round_type`; none when the study
  says no rounding;

- the study's lists: `study$codelists`, its code lists by name
  (`spec/defaults.yml` `codelists:`,
  `list(SEX = c(F = "Female", M = "Male"), ...)`), which a report or a
  template refers to by name, and `study$adam_meta`, its ADaM metadata
  in a define's shape (`spec/defaults.yml` `adam_meta:`, see
  [`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md)):
  `variables` (`dataset`, `variable`, `codelist`) and `codelists`
  (`codelist`, `value`, and `name`, `decode`, `order`, `rank` when
  given), each a
  [`tibble::tribble()`](https://tibble.tidyverse.org/reference/tribble.html),
  a row a line, the rows of the datasets of the data catalog only. Both
  are always written (no rows when the study has none; a spec of the
  sheets has none);

- the study's input data, in two versions, each read when first used
  ([`delayedAssign()`](https://rdrr.io/r/base/delayedAssign.html)):
  `study$adam_org`, an environment with one object per dataset of its
  data catalog (`spec/data.yml`, or the `datasets` sheet), ADSL first,
  the others in the catalog's order, as the file has it (`adsl`:
  `readRDS(file.path(path_adam, "adsl.rds"))`, with
  `|> dplyr::mutate(...)` for a dataset that has a `derive`); and
  `study$adam`, the same datasets with blanks as `NA` (`blank_as_na()`:
  a `""` of a character column or of a factor) and then the levels of
  the code lists `study$adam_meta` maps to the dataset's variables
  (`set_levels(SEX = adam_codes("CL.SEX"), ...)`: each mapped column a
  factor of its list's codes in their order, no labels; the values as
  read). Only the variables adam_meta maps for that dataset get levels:
  a list is never put on a column because of its name, and value-level
  lists are never put on. A dataset with no mapped variable is read with
  blanks as `NA` only (a message says so when the file is sourced and no
  dataset gets levels). The reader follows the file's extension and the
  folder variables of option `tflspec.paths`, as in the ARD program. The
  last lines make the objects the ARD, listing and figure programs read
  (`adsl`) the datasets of `study$adam`: the generated programs always
  read `study$adam`, and `study$adam_org` is there for a program a
  person writes on the data as the file has it.

study.yml's `settings: adam_levels` says whether `study$adam` gets
adam_meta's levels: `define_xml` or `define_spec` (the file whose levels
were applied to adam_meta) as above, or `none` (the default, also when
the key is not there): `study$adam` is `study$adam_org` with blanks as
`NA` only. `codelists` (an older value) is an error. `study$codelists`
and `study$adam_meta` are written either way, so a report's explicit
reference to a study code list works under `none` too. `study$adam`
always has its blanks as `NA`, and `study$adam_org` is always the
dataset as the file has it. The setup's first line says the setting
(`# ADaM levels: define_xml`), and it is part of each ARD's fingerprint
([`tfl_ard_spec_hash()`](https://ichirio.github.io/tflspec/reference/tfl_ard_spec_hash.md)),
so changing it marks the ARD outdated; so are the variables adam_meta
maps and their codes. A spec of the sheets says it on its `study` sheet
(key `adam_levels`).

With option `tflspec.study_setup` set to `TRUE`
([tflspec_code_options](https://ichirio.github.io/tflspec/reference/tflspec_code_options.md))
the ARD, listing and figure programs do not write them again: they start
from the objects (`adsl <- adsl |> order_levels(...)`), and the ARD and
page sections of `study_setup.R`
([`tfl_setup_program()`](https://ichirio.github.io/tflspec/reference/tfl_setup_program.md))
leave the rounding out: it is set once, for every program.

## See also

[tflspec_code_options](https://ichirio.github.io/tflspec/reference/tflspec_code_options.md)

## Examples

``` r
st <- tfl_read_study_spec(system.file("extdata", "spec-yaml", package = "tflspec"))
tfl_study_setup_code(st)
#> [1] "# the study sets no rounding, so r is used;"                                             
#> [2] "# `rounding: sas` in spec/options.yml is the choice for numbers compared with SAS output"
#> [3] "options(rtfreporter.rounding = \"r\", cards.round_type = \"round-to-even\")"             
```
