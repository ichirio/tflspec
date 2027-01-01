# Writing a SPEC: data lines, analyses, study data and figures

This article gathers the rules for writing a report SPEC in four parts:
the data lines, the analysis items, the study’s data and figures. Each
rule comes with a short YAML example and the R code tflspec writes from
it. The data is the package’s fictional example data (`adsl`, `adae`,
`adlb`, `adtte`).

## A study to work in

The examples run in one small study. The chunk below writes its
`study.yml`, `spec/data.yml` (the datasets and the populations) and
`spec/options.yml` (the rounding and the company’s tokens). It makes no
copy of a series; the next paragraph copies one.

``` r

library(tflspec)

study <- file.path(tempdir(), "rules-study")
dir.create(file.path(study, "adam"), recursive = TRUE, showWarnings = FALSE)
sets <- c("adsl", "adae", "adlb", "adtte")
for (x in sets) {
  saveRDS(get(x), file.path(study, "adam", paste0(x, ".rds")))
}
dir.create(file.path(study, "spec", "outputs"), recursive = TRUE, showWarnings = FALSE)
writeLines(c("spec_version: 3", "study_id: RULES-1", "keys: {id: USUBJID}"),
           file.path(study, "study.yml"))
writeLines(c("datasets:", sprintf("  - {dataset: %s, level: ADaM, path: adam/%s.rds}", toupper(sets), sets),
             "populations:", "  - id: SAF", "    dataset: ADSL", "    where: !r SAFFL == \"Y\"",
             "  - id: ITT", "    dataset: ADSL", "    where: !r ITTFL == \"Y\""),
           file.path(study, "spec", "data.yml"))
writeLines(c("rounding: sas", "tokens: {COMPANY: Sample Pharma, STATUS: DRAFT}"),
           file.path(study, "spec", "options.yml"))
outputs <- file.path(study, "spec", "outputs")
```

Most examples name a template of the `tflspec_v1` series. A study reads
its own copy of a template. A study made in tflplanner has the copy of
its series from the start. For a study made another way, as here,
`tflplanner::tfl_copy_templates()` copies the series, whole, into
`spec/series/tflspec_v1/`. A template extends the series’ styles (the
page styles such as `page_standard`, and the looks such as
`style_table`), so the copy holds them too. tflspec reads only the
layout of the copy, and the short helper below makes the same layout. It
copies the whole series folder: the `series.yml`, the templates and the
part files (`options.yml`, `ard_methods.yml`, `ard_statistics.yml`,
`code_templates.yml`, `setup_code.yml`), which
[`tfl_ard_code()`](https://ichirio.github.io/tflspec/reference/tfl_ard_code.md)
reads from the copy.

``` r

copy_series <- function(study, series) {
  to <- file.path(study, "spec", "series")
  dir.create(to, recursive = TRUE, showWarnings = FALSE)
  file.copy(tfl_series_dir(series), to, recursive = TRUE, overwrite = TRUE)
}

invisible(copy_series(study, "tflspec_v1"))
```

One helper does the same steps for each report. It saves the report in
the study, fills its template in
([`tfl_resolve_output()`](https://ichirio.github.io/tflspec/reference/tfl_resolve_output.md)),
and returns the ARD program
([`tfl_ard_code()`](https://ichirio.github.io/tflspec/reference/tfl_ard_code.md))
and the ARD it makes
([`tfl_build_ard()`](https://ichirio.github.io/tflspec/reference/tfl_build_ard.md)).
A second helper prints one section of a program.

``` r

ard_program <- function(file) {
  file.copy(file, file.path(outputs, basename(file)), overwrite = TRUE)
  st <- tfl_read_study_spec(study)
  out <- tfl_resolve_output(tfl_read_output(file.path(outputs, basename(file))), st)
  list(spec = out,
       code = tfl_ard_code(st, output_id = out$id, save = FALSE, part = "body"),
       ard = tfl_build_ard(st, dir = study, output_id = out$id, save = FALSE))
}

# the lines of one "# ---- <name> ----" section of a program
section <- function(code, name) {
  code <- unlist(strsplit(code, "\n", fixed = TRUE))
  heads <- grep("^# ---- ", code)
  from <- grep(paste0("^# ---- ", name, " ----"), code)
  to <- c(heads[heads > from], length(code) + 1L)[[1L]] - 1L
  code[from:to]
}
```

## 1. Data lines

A report’s `data:` is a list of data lines. Each line makes one named
data set in the ARD program (`adsl_sub`, `adlb_sub` …). Its keys run in
a fixed order: `from`, the subjects (`population` or `subjects_in`), the
records `where` keeps, the columns `add` brings from the subjects’ data,
the columns `join` brings from another line, `derive`, `arrange`,
`keep`, `distinct` and `levels`.

### `join:` and `levels:`

``` yaml
data:
  - id: base_alt
    from: ADLB
    where: PARAMCD == "ALT" & ABLFL == "Y"
  - id: adsl_sub
    from: ADSL
    population: SAF
    join: {data: base_alt, vars: {ALT: AVAL}}
    levels: {SEX: [M, F], AGEGR1: {order_by: AGEGR1N}}
```

`join:` adds variables of a line above it by a key: `data` is the line,
`vars` the variables (`{<new name>: <variable>}`, or a list to keep the
names), `by` the key (the subject when it is not written). A list of
maps joins several lines. A key with two rows in the joined line, or a
name the line already has, is an error.

`levels:` gives the order of a variable’s values: the values themselves,
or `order_by:` another variable. The report then puts no code list of
the study on that variable. A value that is not listed stops the
program; a missing or blank one is `NA`. A report that gives one
variable both `levels:` and `codelists:` is an error: keep one.

### `where:` as a variable and a value

A condition is R (`where: !r AESER == "Y"`), or a map of a variable and
its value – the form most conditions of a study are:

``` yaml
data:
  - id: aes
    from: ADAE
    where: {AESER: Y, AESEV: [MODERATE, SEVERE]}
```

One value is “equal”, a list of values is “one of”, two variables are
“both”. `~` is a blank (`NA` or empty text). In a list of conditions the
map is one more condition (all hold):
`where: [{AESER: Y}, !r 'AESTDY > 1']`. A range, “not”, an “or” between
two variables and a function stay `!r`. The same form is taken
everywhere a condition is: a template’s lines and its arguments that
take a condition, analysis items, the populations, record sets and group
levels of `data.yml`, and
[`plan_filter()`](https://ichirio.github.io/rtfreporter/reference/plan_filter.html)
(there the variables are the ARD’s columns).

| the SPEC | the program’s [`filter()`](https://rdrr.io/r/stats/filter.html) |
|----|----|
| `{AESER: Y}` | `filter(AESER == "Y")` |
| `{AESEV: [MODERATE, SEVERE]}` | `filter(AESEV %in% c("MODERATE", "SEVERE"))` |
| `{AESER: Y, TRTEMFL: Y}` | `filter(AESER == "Y", TRTEMFL == "Y")` |
| `{AVISITN: [1, 2]}` | `filter(AVISITN %in% c(1, 2))` |
| `{SITEID: 001}` | `filter(SITEID == "001")` |
| `{AESER: [Y, ~]}` | `filter(AESER == "Y" \| is.na(AESER) \| AESER == "")` |

Values are read as they stand, without quotes: `Y`, `N`, `ON`, `OFF` are
text, a number that begins with `0` (`001`) is the text as written, any
other number is a number. `true` and `false` unquoted are YAML’s yes and
no, not text: write `'true'` in quotes, or the condition as R. A
forgotten value (`{AESER: }`), an empty list, a map as a value
(`{AESER: {not: Y}}`) and a key that is no variable name
(`{'AGE >= 65': 1}`) are errors that say how to write them.

The SPEC file keeps a condition as it was written. The sheets (Excel)
hold the R condition; written back to YAML from the sheets, each
condition is `!r` text, not the map (tflplanner keeps the form of a
condition the person did not change).

### `then:` is R at the end of the line

`then:` is R that is piped onto the end of the line’s data. It runs
after all the other keys (and after the code lists’ levels). It is
written as it stands. The data is its first argument, and it may be a
pipe of several steps.

A line with `code:` cannot have `then:`. `code:` makes the whole data
itself, so there is no end to pipe onto.

### A report line with `code:` replaces the template’s line

A report on a template may write a data line with the id of one of the
template’s lines. The two are then put together:

- A report line **without** `code:` is merged key by key. The report’s
  keys replace the template’s keys of the same name, except two: a
  `where:` is added to the template’s conditions (both hold), and a
  `then:` runs before the template’s step. `!unset` on either takes the
  template’s away. The template’s other keys stay.
- A report line **with** `code:` replaces the template’s line whole.
  None of the template’s keys stay. Give the line its `from` too.

Here a demographics report keeps the template’s analyses but makes the
subjects’ data with its own R:

``` yaml
id: T-1
kind: table
label: Demographics, adult subjects
data:
  - id: adsl_sub
    from: ADSL
    code: !r 'adsl |> dplyr::filter(SAFFL == "Y", AGE >= 18)'
template:
  name: tflspec_v1/t_summary
  from: ADSL
  population: SAF
  by: TRT01A
  continuous: [AGE]
  categorical: [SEX, RACE]
  analysis_ids: {AGE: AGE_STATS}
```

``` r

dm <- ard_program(file.path(tempdir(), "T-1.yml"))
cat(section(dm$code, "data"), sep = "\n")
# ---- data ----
# adsl_sub: made by its code, from ADSL.
adsl_sub <- adsl |> filter(SAFFL == "Y", AGE >= 18)
```

The template’s line had `population: SAF`. The report’s line replaced
it, so the program has only the report’s R.

### The shift template’s `rec_sub` line

The `tflspec_v1/t_shift` template counts the subjects of a lab test by
the normal range indicator at baseline (`BNRIND`) and after it
(`ANRIND`). It does not choose the records. The report’s `rec_sub` line
does: `where:` keeps the records to choose from, and `then:` picks one
record a subject and test.

Here the worst record is the first of High, Low and Normal. The report
line has no `code:`, so it is merged key by key: the template’s `from`,
`subjects_in` and `add` stay, and the report’s `where:` is added to the
template’s conditions.

``` yaml
id: T-4
kind: table
label: Shift in normal range indicator, baseline to worst
data:
  - id: rec_sub
    where: !r PARAMCD %in% c("ALT", "HGB") & AVISIT != "WORST POST-BASELINE" & is.na(ABLFL)
    then: !r 'dplyr::arrange(match(ANRIND, c("HIGH", "LOW", "NORMAL"))) |> dplyr::distinct(USUBJID, PARAMCD, .keep_all = TRUE)'
template:
  name: tflspec_v1/t_shift
  from: ADLB
  by: TRT01A
```

``` r

lab <- ard_program(file.path(tempdir(), "T-4.yml"))
cat(section(lab$code, "data"), sep = "\n")
# ---- data ----
# adsl_sub: the subjects. population SAF
adsl_sub <- filter(adsl, SAFFL == "Y")
# rec_sub: the records. ADLB of the subjects of adsl_sub, TRT01A, TRT01A from
# ADSL
rec_sub <- adlb |>
  select(-any_of("TRT01A")) |>
  inner_join(
    select(adsl_sub, USUBJID, TRT01A),
    by = "USUBJID",
    relationship = "many-to-one"
  ) |>
  filter(
    PARAMCD %in% c("ALT", "HGB"),
    AVISIT != "WORST POST-BASELINE",
    is.na(ABLFL)
  ) |>
  arrange(match(ANRIND, c("HIGH", "LOW", "NORMAL"))) |>
  distinct(USUBJID, PARAMCD, .keep_all = TRUE) |>
  order_levels(c("PARAMCD", "ANRIND"), one_to_one = TRUE)
```

The [`filter()`](https://rdrr.io/r/stats/filter.html) comes from
`where:`; the `arrange()` and `distinct()` are the `then:`, last.
(`is.na(ABLFL)` and not `ABLFL != "Y"`: the programs read blanks as
`NA`. See part 3.)

## 2. Analysis items

### `analyses: {per, ids}`

A template’s analysis item is one block of the SPEC. Its `analyses:` key
says how many analyses it makes, and their ids (`analysis_id`):

| `analyses:` | the analyses | their ids |
|----|----|----|
| no `per` | one | the item’s `id` |
| `per: variable` | one a variable | the variable’s name, or its entry in `ids` |
| `per: level` | one a depth of a hierarchy | `<id>_ANY`, `<id>_L1`, `<id>_L2` … (`id_prefix: ""`: `ANY`, `L1` …) |
| `per: [columns]` | one a value of the columns | the columns’ values joined by `_`, upper case |

`ids` gives an analysis its own id. In the demographics template it is
the param `analysis_ids` (above, `{AGE: AGE_STATS}`):

      - id: CONT
        analyses: {per: variable, ids: "{analysis_ids}"}

``` r

unique(dm$ard$analysis_id)
#> [1] "BIGN"      "AGE_STATS" "SEX"       "RACE"
```

The hierarchy template counts by depth. `ANY` is any record, `L1` the
first level (here the body systems), `L2` the second (the preferred
terms):

      - id: HIER
        analyses: {per: level, id_prefix: "", ids: "{analysis_ids}"}   # ANY, L1, L2, ...

``` yaml
id: T-2
kind: table
label: Treatment-emergent adverse events
data:
  - id: rec_sub
    where: !r TRTEMFL == "Y"
template:
  name: tflspec_v1/t_hierarchy
  from: ADAE
  by: TRT01A
  hierarchy: [AEBODSYS, AEDECOD]
```

``` r

ae <- ard_program(file.path(tempdir(), "T-2.yml"))
code <- section(ae$code, "analyses")
cat(code[grep("^# HIER: each depth", code):length(code)], sep = "\n")
# HIER: each depth an analysis (ANY, L1, L2); the by counts are BIGN's
.ard_hier <- .ard_hier |>
  filter(!variable %in% "TRT01A") |>
  mutate(analysis_id = case_when(
    variable == "..ard_hierarchical_overall.." ~ "ANY",
    variable == "AEBODSYS" ~ "L1",
    variable == "AEDECOD" ~ "L2",
    .default = analysis_id))
ard <- bind_items(.ard_bign, .ard_hier)
```

``` r

unique(ae$ard$analysis_id)
#> [1] "BIGN" "ANY"  "L1"   "L2"
```

The shift template makes one analysis a test: a value of `PARAMCD`. Its
id is the value (`ALT`, `HGB`), or the value’s entry in the param
`analysis_ids`:

      - id: SHIFT
        analyses: {per: ["{param_var}"], ids: "{analysis_ids}"}   # ALT, HGB, ...

``` r

unique(lab$ard$analysis_id)
#> [1] "BIGN"       "ALT"        "HGB"        "ANY_RECORD"
```

On an item with condition rows (`conditions:`), a row may give its own
`analysis_id`. That id is then used instead.

### BIGN

Each report has one `BIGN` analysis: the subjects of each column, the
column header’s N. The templates write it first, on the data row their
`col_header_n_data` param names (`adsl_sub`, unless the report gives
another). A subject with several rows there is counted once in each
column:

      - id: BIGN
        label: Subjects per group
        method: categorical
        data: "{col_header_n_data}"
        by: ["{page_by}"]
        variables: ["{by}"]

The percentages’ denominator is the template’s `denominator` param, a
data row of its own. Left empty, it is `col_header_n_data`’s row, so the
percentages and the header N count the same subjects. The program names
the row:

``` r
code <- section(ae$code, "analyses")
cat(code[2:7], grep("denominator", code, value = TRUE), sep = "\n")
# BIGN: Subjects per group
.ard_bign <- adsl_sub |>
  mutate(across(where(is.character), ~ na_if(.x, ""))) |>
  ard_or_none(ard_tabulate, variables = TRT01A) |>
  fmt_ard(
    modifyList(
    denominator = adsl_sub,
```

``` r

bign <- ae$ard[ae$ard$analysis_id == "BIGN" & ae$ard$stat_name == "n", ]
data.frame(arm = unlist(bign$variable_level), N = unlist(bign$stat))
#>       arm  N
#> 1  Drug X 80
#> 2 Control 78
```

A lab table whose percentages are of the subjects tested for each
parameter, with the header’s N still the analysis set’s, adds a data row
of one row a subject and parameter and names it in `denominator`. Each
parameter’s count comes from the analysis’s `by`:

``` yaml
data:
  - id: rec_den
    from: rec_sub
    distinct: [USUBJID, PARAMCD]
template:
  name: tflspec_v1/t_shift
  denominator: rec_den
```

## 3. Study data: `study$adam` and `study$adam_org`

The study’s setup file is sourced by every program.
[`tfl_study_setup_code()`](https://ichirio.github.io/tflspec/reference/tfl_study_setup_code.md)
writes it. It reads each dataset in two versions, each when it is first
used:

- `study$adam_org`: the dataset as the file has it.
- `study$adam`: the same dataset with blanks as `NA` (`blank_as_na()`),
  then, when the study’s `settings: adam_levels` asks for them (see
  below), the levels of the columns the study’s ADaM metadata maps
  (`set_levels()`).

The generated ARD, listing and figure programs always read `study$adam`.
`study$adam_org` is there for a program a person writes on the data as
the file has it. A program run without the setup file reads the files
itself, in the same way (blanks as `NA`, then the levels the study’s
`adam_levels` asks for). Here is the shift report’s program from part 1:

``` r

cat(section(lab$code, "input data"), sep = "\n")
# ---- input data ----
adsl <- readRDS("adam/adsl.rds") |>
  blank_as_na() |>
  order_levels("BNRIND")
adlb <- readRDS("adam/adlb.rds") |>
  blank_as_na() |>
  order_levels("BNRIND", from = adsl)
```

The levels come from the study’s ADaM metadata, `spec/defaults.yml`’s
`adam_meta:` (the rows of a Define-XML: `variables` maps a dataset’s
column to a code list, `codelists` gives each list’s values in order).
Here it maps ADSL’s `SEX`, and `study.yml` chooses `define_spec` (see
`adam_levels` below) so that the levels are applied:

``` r

cat("adam_meta:",
    "  variables:",
    "    - {dataset: ADSL, variable: SEX, codelist: CL.SEX}",
    "  codelists:",
    "    - {codelist: CL.SEX, value: F, decode: Female, order: 1}",
    "    - {codelist: CL.SEX, value: M, decode: Male, order: 2}",
    file = file.path(study, "spec", "defaults.yml"), sep = "\n", append = TRUE)
cat("settings: {adam_levels: define_spec}",
    file = file.path(study, "study.yml"), sep = "\n", append = TRUE)
```

``` r

setup <- tfl_study_setup_code(tfl_read_study_spec(study))
cat(setup, sep = "\n")
# ADaM levels: define_spec

# the study's rounding (every ARD and report program)
options(rtfreporter.rounding = "sas", cards.round_type = "round-half-up")

study <- list(adam_org = new.env(), adam = new.env())

# the study's code lists, by name (spec/defaults.yml codelists:, then its series')
study$codelists <- list(
  # from series tflspec_v1
  SEX = c(F = "Female", M = "Male"),
  AGEGR1 = c(`<65` = "<65 years", `>=65` = ">=65 years"),
  RACE = c(
    WHITE = "White",
    `BLACK OR AFRICAN AMERICAN` = "Black or African American",
    ASIAN = "Asian",
    `AMERICAN INDIAN OR ALASKA NATIVE` = "American Indian or Alaska Native",
    `NATIVE HAWAIIAN OR OTHER PACIFIC ISLANDER` = "Native Hawaiian or Other Pacific Islander",
    OTHER = "Other"
  ),
  ETHNIC = c(
    `HISPANIC OR LATINO` = "Hispanic or Latino",
    `NOT HISPANIC OR LATINO` = "Not Hispanic or Latino",
    `NOT REPORTED` = "Not Reported",
    UNKNOWN = "Unknown"
  )
)

# the study's ADaM metadata: each variable's code list, and the code lists
# (spec/defaults.yml adam_meta:)
study$adam_meta <- list(
  variables = tibble::tribble(
    ~dataset, ~variable, ~codelist,
    "ADSL",   "SEX",     "CL.SEX"
  ),
  codelists = tibble::tribble(
    ~codelist, ~value, ~decode,  ~order,
    "CL.SEX",  "F",    "Female", 1L,
    "CL.SEX",  "M",    "Male",   2L
  )
)

# the study's input data, read when first used: study$adam_org (the ADaM as read,
# with the catalog's derive), study$adam (blanks as NA, then the levels of the code
# lists adam_meta maps to its variables; adam_levels: define_spec)
delayedAssign("adsl", readRDS("adam/adsl.rds"), assign.env = study$adam_org)
delayedAssign("adae", readRDS("adam/adae.rds"), assign.env = study$adam_org)
delayedAssign("adlb", readRDS("adam/adlb.rds"), assign.env = study$adam_org)
delayedAssign("adtte", readRDS("adam/adtte.rds"), assign.env = study$adam_org)
delayedAssign(
  "adsl",
  study$adam_org$adsl |>
    blank_as_na() |>
    set_levels(SEX = adam_codes("CL.SEX")),
  assign.env = study$adam
)
delayedAssign("adae", blank_as_na(study$adam_org$adae), assign.env = study$adam)
delayedAssign("adlb", blank_as_na(study$adam_org$adlb), assign.env = study$adam)
delayedAssign(
  "adtte",
  blank_as_na(study$adam_org$adtte),
  assign.env = study$adam
)

# (the objects the ARD, listing and figure programs read: study$adam's)
delayedAssign("adsl", study$adam$adsl)
delayedAssign("adae", study$adam$adae)
delayedAssign("adlb", study$adam$adlb)
delayedAssign("adtte", study$adam$adtte)
```

The setup’s functions come from the study’s helpers
([`tfl_helpers_code()`](https://ichirio.github.io/tflspec/reference/tfl_helpers_code.md)).
Run both, and compare the two versions of ADLB:

``` r

env <- new.env()
old <- setwd(study)
eval(parse(text = tfl_helpers_code()), env)
eval(parse(text = setup), env)
lb_org <- env$study$adam_org$adlb   # (read here, when first used)
lb <- env$study$adam$adlb
sl <- env$study$adam$adsl
setwd(old)

table(lb_org$ABLFL, useNA = "ifany")   # as read: "" and "Y"
#> 
#>         Y 
#> 7926  948
table(lb$ABLFL, useNA = "ifany")       # blanks as NA
#> 
#>    Y <NA> 
#>  948 7926
levels(sl$SEX)                         # CL.SEX's values, in order
#> [1] "F" "M"
```

So a condition on a blank is written `is.na(ABLFL)`, not `ABLFL == ""`.

### `adam_levels: define_xml | define_spec | none`

`study.yml`’s `settings: adam_levels` says whether `study$adam` gets the
levels of `adam_meta`:

- `define_xml` or `define_spec` (the file whose levels were applied to
  `adam_meta`): blanks as `NA`, then the levels of the columns
  `adam_meta` maps.
- `none` (the default, also when the key is not there): blanks as `NA`
  only.

`codelists`, an older value of this setting, is an error. The setup
above was written under `define_spec`, so its first line says the
setting and `study$adam` got the levels. Changing the study to `none`:

``` r

y <- file.path(study, "study.yml")
writeLines(sub("define_spec", "none", readLines(y), fixed = TRUE), y)
cat(tfl_study_setup_code(tfl_read_study_spec(study)), sep = "\n")
# ADaM levels: none

# the study's rounding (every ARD and report program)
options(rtfreporter.rounding = "sas", cards.round_type = "round-half-up")

study <- list(adam_org = new.env(), adam = new.env())

# the study's code lists, by name (spec/defaults.yml codelists:, then its series')
study$codelists <- list(
  # from series tflspec_v1
  SEX = c(F = "Female", M = "Male"),
  AGEGR1 = c(`<65` = "<65 years", `>=65` = ">=65 years"),
  RACE = c(
    WHITE = "White",
    `BLACK OR AFRICAN AMERICAN` = "Black or African American",
    ASIAN = "Asian",
    `AMERICAN INDIAN OR ALASKA NATIVE` = "American Indian or Alaska Native",
    `NATIVE HAWAIIAN OR OTHER PACIFIC ISLANDER` = "Native Hawaiian or Other Pacific Islander",
    OTHER = "Other"
  ),
  ETHNIC = c(
    `HISPANIC OR LATINO` = "Hispanic or Latino",
    `NOT HISPANIC OR LATINO` = "Not Hispanic or Latino",
    `NOT REPORTED` = "Not Reported",
    UNKNOWN = "Unknown"
  )
)

# the study's ADaM metadata: each variable's code list, and the code lists
# (spec/defaults.yml adam_meta:)
study$adam_meta <- list(
  variables = tibble::tribble(
    ~dataset, ~variable, ~codelist,
    "ADSL",   "SEX",     "CL.SEX"
  ),
  codelists = tibble::tribble(
    ~codelist, ~value, ~decode,  ~order,
    "CL.SEX",  "F",    "Female", 1L,
    "CL.SEX",  "M",    "Male",   2L
  )
)

# the study's input data, read when first used: study$adam_org (the ADaM as read,
# with the catalog's derive), study$adam (blanks as NA; adam_levels: none, so no levels)
delayedAssign("adsl", readRDS("adam/adsl.rds"), assign.env = study$adam_org)
delayedAssign("adae", readRDS("adam/adae.rds"), assign.env = study$adam_org)
delayedAssign("adlb", readRDS("adam/adlb.rds"), assign.env = study$adam_org)
delayedAssign("adtte", readRDS("adam/adtte.rds"), assign.env = study$adam_org)
delayedAssign("adsl", blank_as_na(study$adam_org$adsl), assign.env = study$adam)
delayedAssign("adae", blank_as_na(study$adam_org$adae), assign.env = study$adam)
delayedAssign("adlb", blank_as_na(study$adam_org$adlb), assign.env = study$adam)
delayedAssign(
  "adtte",
  blank_as_na(study$adam_org$adtte),
  assign.env = study$adam
)

# (the objects the ARD, listing and figure programs read: study$adam's)
delayedAssign("adsl", study$adam$adsl)
delayedAssign("adae", study$adam$adae)
delayedAssign("adlb", study$adam$adlb)
delayedAssign("adtte", study$adam$adtte)
```

The setting is part of each ARD’s fingerprint, so changing it marks the
ARD outdated. Under `none`, a report’s own levels and labels still work.

## 4. Figures: a figure content function’s card

A figure report may draw its content with a figure content function. It
is the one card of the report’s `content:`, written like any other card,
`- <function>: {<args>}`. There are two functions:

- `km_curves`: Kaplan-Meier curves. Its arguments are the model’s `by`,
  `time` and `censor`, then the function’s params (`time_unit`,
  `x_label`, `y_label`, `legend_position`).
- `forest_hr`: a forest plot of hazard ratios. It reads the ARD’s `HR`
  analysis. Its arguments are its params (`compare`, `favours` …).

The card is the content alone. An argument the function does not take,
or a missing model argument, stops with a message. The old key `figure:`
stops too, saying to write the card.

``` yaml
id: F-1
kind: figure
template: {name: [tflspec_v1/page_standard, tflspec_v1/style_figure]}
label: Overall survival
data:
  - id: adsl_sub
    from: ADSL
    population: ITT
  - id: adtte_sub
    from: ADTTE
    subjects_in: adsl_sub
    add: [TRT01A]
    where: !r PARAMCD == "OS"
    then: !r tte_time("months")
analysis:
  - {id: BIGN, method: categorical, data: adsl_sub, variables: [TRT01A]}
content:
  - km_curves:
      by: TRT01A
      time: AVAL
      censor: CNSR
      time_unit: months
      legend_position: bottom
```

[`tfl_content_code()`](https://ichirio.github.io/tflspec/reference/tfl_content_code.md)
writes the call:

``` r

km <- tfl_read_output(file.path(outputs, "F-1.yml"))
cat(tfl_content_code(km), sep = "\n")
# the figure content km_curves()
km_fit <- ggsurvfit::survfit2(
  survival::Surv(AVAL, CNSR == 0) ~ TRT01A,
  data = adtte_sub,
  conf.type = "log-log"
)
content <- km_curves(
  km_fit = km_fit,
  ard = ard,
  params = list(
    time_unit = "months",
    legend_position = "bottom"
  )
)
```

A forest plot needs only its params:

``` yaml
content:
  - forest_hr:
      compare: Drug X
```

[`tfl_template_to_spec()`](https://ichirio.github.io/tflspec/reference/tfl_template_to_spec.md)
writes this card for the series templates `tflspec_v1/f_km_fn` and
`tflspec_v1/f_forest_hr`.

The functions can also be called directly. Here is the call above on the
example data. The legend shows each arm’s N from BIGN:

``` r

adsl_sub <- adsl[adsl$ITTFL == "Y", ]
adtte_sub <- merge(adtte[adtte$PARAMCD == "OS", setdiff(names(adtte), "TRT01A")],
                   adsl_sub[, c("USUBJID", "TRT01A")], by = "USUBJID")
# OS is in months (AVALU); a study's program converts AVAL with tte_time(adtte_sub, "months")

ard <- cards::ard_tabulate(adsl_sub, variables = TRT01A)
ard$analysis_id <- "BIGN"

km_fit <- ggsurvfit::survfit2(survival::Surv(AVAL, CNSR == 0) ~ TRT01A, data = adtte_sub)
km_curves(km_fit, ard = ard, params = list(time_unit = "months", legend_position = "bottom"))
```

![Plot illustrating 'Survival Probability' created with the 'ggsurvfit'
R package.](spec-rules_files/figure-html/unnamed-chunk-27-1.png)
