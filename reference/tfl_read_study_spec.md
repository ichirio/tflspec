# Read a study's YAML spec

`tfl_read_study_spec()` reads the study-level files (every one optional)
and `tfl_read_outputs()` the report files under `spec/outputs/`
(subfolders too; a file with `outputs:` holds several). An id in two
files stops the read. A `spec/codelists.yml` is not read (a code list is
the study's, `codelists:` in `spec/defaults.yml`, or a report's), with a
message.

## Usage

``` r
tfl_read_study_spec(dir)

tfl_read_outputs(dir, skip_bad = FALSE)
```

## Arguments

- dir:

  The study folder (holds `study.yml` and `spec/`).

- skip_bad:

  `TRUE` to leave out a report file that cannot be read, with a warning
  naming it (`tfl_read_outputs()`); `FALSE` (default) to stop there.

## Value

`tfl_read_study_spec()`: a list of class `tfl_study_spec` – `study`
(`study.yml`, its `tokens:` the study's tokens), `data`, `options`
(`spec/options.yml`: `rounding`, `"sas"`, `"r"` or `NULL`, `tokens`, a
named list, empty when the study has none, and `options`, rtfreporter's
and tflspec's options that are not a look, by name, as a named list: the
look options, the font and its size, are the series style's),
`series_tokens` (the series' default tokens: its series copies'
`options.yml` `tokens:`, a named list), `codelists` (the study's code
lists by name, each a character vector of the codes in order, named by
the code when the list has labels: `c(F = "Female", M = "Male")`),
`adam_meta` (a `tfl_define`, its tables empty when `defaults.yml` has no
`adam_meta:`), `figure_style` (`defaults.yml`'s `figure_style:`: the
study's figure style standard, tflspec's built-in one for a part it does
not give), `toc`, `dir`. A `spec/patterns/` file stops the read (an old
form: a page is a page set, `styles: <name>: page:`).
`tfl_read_outputs()`: a named list of `tfl_output`, by id.

The keys a file takes are a closed list: a key of `study.yml` (its top
level, `settings:`, `ai:`, `keys:`), a report file or `defaults.yml`
(its top level, a step's block, `options:`) or `options.yml`
(`rounding`, `tokens`) that the list does not have stops the read, every
such key of the read in one error of class `tflspec_spec_keys` (fields
`file`, `keys`, `problems`: a row a key, with what to write instead; for
`tfl_read_study_spec()` also `spec`, the study read with those keys left
out).
[`tfl_check_spec()`](https://ichirio.github.io/tflspec/reference/tfl_check_spec.md)
gives them as rows.

## Details

`spec/options.yml` holds the two values of the whole study that are not
a look: `rounding:` (`sas`, a half away from zero, or `r`, a half to
even), which every report of the study uses whatever a layer, a template
or the report says, and `tokens:`, the company's default tokens (the
lowest layer: a report's `tokens:` \> study.yml `tokens:` \> options.yml
`tokens:`). A token a report's page says that none of them gives takes
the series' default: the `tokens:` of the `options.yml` of the study's
series copies (`spec/series/<series>/options.yml`; a name two copies
give with different values is the study's to give):

    rounding: sas
    tokens:
      COMPANY: Sample Pharma

Every report and ARD program's setup sets the rounding
(`options(rtfreporter.rounding = , cards.round_type = )`); a report's
`plan_digits(rounding = )`, or its `!unset`, is an error
([`tfl_resolve_output()`](https://ichirio.github.io/tflspec/reference/tfl_resolve_output.md)).
The file's keys are a closed list: `rounding` and `tokens` (`options:`
is read from `defaults.yml` still). A study with no file has no rounding
and no tokens. `defaults.yml` `force:` is an old form and stops, as does
the other old place of the rounding, study.yml's `settings: rounding`.

`spec/defaults.yml` holds the study's code lists and its ADaM metadata,
two things kept apart:

- `codelists:` the study's code lists for display, by name
  (`SEX: [{value: F, label: Female}, ...]`; the lists of value-level
  metadata too). A report or a template refers to one by its name, in R
  (a content argument `!r study$codelists$SEX`, as a
  `tflspec_v1/t_summary` report's `value_labels` names `SEX`, `RACE`,
  `ETHNIC` and `AGEGR1`); a reference to a list the study has not got is
  left out when the report is resolved. No list reaches a report through
  its template: a report's code lists are its own (`codelists:` in its
  file). A report's list of a variable is written in place
  (`SEX: [{value: F, label: Female}, ...]`) or names one of the study's
  lists: `SEX: {list: SEX}` (all its codes, in its order) or
  `SEX: {list: SEX, codes: [M, F]}` (those codes, in the order written).
  The labels are the study's list's, and the programs are written as
  from the same list written in place
  ([`tfl_resolve_output()`](https://ichirio.github.io/tflspec/reference/tfl_resolve_output.md));
  a list the study has not got, or a code its list has not got, stops
  there, naming the report, the variable and the list. The sheets keep
  the reference in the codelists sheet's `list` column
  ([`tfl_sheets_from_yaml()`](https://ichirio.github.io/tflspec/reference/tfl_sheets_from_yaml.md)).

- `adam_meta:` the ADaM metadata in the shape
  [`tfl_read_define()`](https://ichirio.github.io/tflspec/reference/tfl_read_define.md)
  gives (until a define is read): each part a list of rows,
  `variables: [{dataset: ADSL, variable: SEX, codelist: CL.SEX}, ...]`
  (the code list's OID) and
  `codelists: [{codelist: CL.SEX, name: Sex, value: F, decode: Female, order: 1}, ...]`
  (a value a row); `datasets:`, `external:` and `value_level:` may be
  given too. A row may give any column of the define's table, the others
  are `NA`. A part or a column the define does not have stops the read,
  as do a variable or a value given twice and a variable whose code list
  is not there. Under study.yml's `settings: adam_levels: define_xml` or
  `define_spec` `study$adam` gets the levels of the code lists it maps
  to each dataset's variables, and of those only
  ([`tfl_study_setup_code()`](https://ichirio.github.io/tflspec/reference/tfl_study_setup_code.md));
  a value that reads as yes or no in YAML (`Y`, `N`) is written in
  quotes.

`spec/defaults.yml` holds only what the whole study has: `codelists:`,
`adam_meta:` and `figure_style:` (the study's ARD statistics are its
copy of the part file `ard_statistics.yml`,
[`tfl_read_ard_statistics()`](https://ichirio.github.io/tflspec/reference/tfl_read_ard_methods.md)).
The study's page and content defaults are its copy of the series
(`spec/series/<series>/templates/`: the page in its page styles,
`page_standard.yml` and the others, the table's cards, each with an
`id:`, in `style_table.yml`), which every report reaches through the
template it names (`template: <series>/<name>`,
[`tfl_resolve_output()`](https://ichirio.github.io/tflspec/reference/tfl_resolve_output.md)).
The old places stop with the classed error below, each saying where it
moved: `defaults.yml`'s `styles:`, `data:`, `content:` and `page:` (the
study's page sets and its step defaults) and `ard_statistics:`,
study.yml's `settings: style`, and a `spec/patterns/` file. The keys a
file takes are a closed list: a key the list has not stops too.

## Examples

``` r
d <- system.file("extdata", "spec-yaml", package = "tflspec")
s <- tfl_read_study_spec(d)
names(s)
#> [1] "study"         "data"          "options"       "series_tokens"
#> [5] "codelists"     "adam_meta"     "figure_style"  "toc"          
#> [9] "dir"          
```
