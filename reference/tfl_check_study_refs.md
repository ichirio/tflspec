# Check the references to the study's code lists, in memory

The part of
[`tfl_check_spec()`](https://ichirio.github.io/tflspec/reference/tfl_check_spec.md)
that looks up what each report names of the study's code lists
([`tfl_study_refs()`](https://ichirio.github.io/tflspec/reference/tfl_study_refs.md):
a code list `{list: X}`, a code its `codes:` picks, a
`study$codelists$X` in its own R text) in the study's lists
(`spec/defaults.yml` `codelists:`), on a study and reports held in
memory: what a writer has before it writes.
[`tfl_check_spec()`](https://ichirio.github.io/tflspec/reference/tfl_check_spec.md)
reads the study folder and gives the same rows; the writer runs it
before it writes, on the files as read and as it would write them, and
stops on a row the new text has and the old has not (the same report,
`part`, `item`, `list` and `code`; the message is not compared, as it
names the study's lists). A template's default reference is not the
report's and is not checked.

## Usage

``` r
tfl_check_study_refs(study, outputs)
```

## Arguments

- study:

  A study read with
  [`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md)
  (its code lists as changed in memory, if they are).

- outputs:

  The reports as read
  ([`tfl_read_output()`](https://ichirio.github.io/tflspec/reference/tfl_read_output.md),
  not resolved): a list of `tfl_output`, named by id (an unnamed one by
  its id), or one `tfl_output`.

## Value

A data frame as
[`tfl_check_spec()`](https://ichirio.github.io/tflspec/reference/tfl_check_spec.md)'s
(`output_id`, `part`, `item`, `level`, `message`) and `list` and `code`,
a row a name or a code the study has not got, or a list of it that is
empty: `level` `"error"`, `part` `"codelists"`, `item` the variable of a
code list or the place of the R text (`content: plan_labels / RACE`),
`list` the study's list named, `code` the codes picked it has not got
(`" | "` between two; `NA` for a list). Zero rows when every reference
is the study's. Attribute `unresolved`: the reports whose own code lists
name a list or a code the study has not got (they cannot be resolved).

## See also

[`tfl_check_spec()`](https://ichirio.github.io/tflspec/reference/tfl_check_spec.md),
[`tfl_study_refs()`](https://ichirio.github.io/tflspec/reference/tfl_study_refs.md)

## Examples

``` r
d <- system.file("extdata", "spec-yaml", package = "tflspec")
st <- tfl_read_study_spec(d)
o <- tfl_output("T-1", "table", codelists = list(SEX = list(list = "GENDER")),
                template = list(name = c("tflspec_v1/page_standard", "tflspec_v1/style_table")))
tfl_check_study_refs(st, list(o))
#>   output_id      part item level
#> 1       T-1 codelists  SEX error
#>                                                                                                                                                                                                                                  message
#> 1 the code list of SEX refers to the study's list GENDER, which the study has not got (spec/defaults.yml `codelists:` and its series' have SEX, AGEGR1, RACE, ETHNIC). Add the list to the study's lists, or refer to one the study has.
#>     list code
#> 1 GENDER <NA>
```
