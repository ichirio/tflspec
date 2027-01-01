# A fingerprint of one output's ARD definition

The md5 of what makes an output's ARD: its analysis rows and the data,
populations and study keys they use, and the content of the study's own
function files (the study key `source`; a file not there counts as
`"missing"`). An ARD built from a definition whose fingerprint differs
from the one now is outdated. A column blank in every analysis row of
the output does not count, so a column added to the definition later
leaves the fingerprints as they were. The study key `adam_levels`
(study.yml's `settings: adam_levels`, which
[`tfl_sheets_from_spec()`](https://ichirio.github.io/tflspec/reference/tfl_sheets_from_yaml.md)
puts on the `study` sheet when it is `none`) counts: `none` gives
another fingerprint than `codelists`, the default, which leaves it as it
was. Under `codelists`, the study's ADaM metadata (`spec$adam_meta`,
which a YAML study's ARD definition carries:
[`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md)'s
`adam_meta` for the study's datasets) counts too, for the datasets the
output reads: each variable it maps and the codes it puts on it, in
order. A study whose adam_meta maps none of them keeps its fingerprints.

## Usage

``` r
tfl_ard_spec_hash(spec, output_id, dir = ".", codelists = NULL)
```

## Arguments

- spec:

  An
  [`tfl_ard_spec()`](https://ichirio.github.io/tflspec/reference/tfl_ard_spec.md).

- output_id:

  The output.

- dir:

  The study folder, which `source` files are relative to.

- codelists:

  As
  [`tfl_ard_code()`](https://ichirio.github.io/tflspec/reference/tfl_ard_code.md):
  they change the ARD, so they are part of the fingerprint (only when
  there are some): their codes, order and `under`, not their labels.

## Value

A single string.

## Details

The fingerprint is the same on every platform, in every locale and at
every console width: its text is a fixed serialisation of the values
(not their printed form), hashed as UTF-8 bytes with `\n` line ends; the
analyses are in the C locale's order of `analysis_id`; a function file
is read with its line ends as `\n` (checked out as CRLF or LF, the same
file) and its path with `/` (`R\fns.R` and `R/fns.R` the same file).
