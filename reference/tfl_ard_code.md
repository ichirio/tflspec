# The R code that makes the study's ARD

One cards / cardx call per analysis row, each result under a name of its
own (`.ard_<analysis_id>`) and tagged with its `output_id`,
`analysis_id` and `population_id` (`tag_ard()`), bound into one ARD
named `ard`, each report's rows saved to its own file (`save_ard()`:
`output/ard/report/<id>.rds`) and the study ARD collected from them
(`collect_ard()`: `output/ard/ard.rds`). Only the object named `ard`
joins the study ARD: a report of several ARDs binds them into it
(`ard <- bind_items(.ard_a, .ard_b)`), and a report with analyses that
make no ARD (models only) stops (class `tflspec_no_report_ard`). The
code runs from the study folder, and reads as a person writes it: the
tidyverse layout (a call on one line when it fits in 80 characters, else
an argument a line), dplyr verbs for the data
([`filter()`](https://rdrr.io/r/stats/filter.html), `mutate()`,
`select()`), and a `custom` analysis's code: one expression as it is,
with the program's names in place of `data` and `population`; code of
several expressions (or one that assigns a name) as written, in a scope
of its own, `.ard_<id> <- local({ data <- <analysis data>; ... })`, so
what it assigns (`data$TRT01A <- `, a model) changes nothing of the
program's.

## Usage

``` r
tfl_ard_code(
  spec,
  output_id = NULL,
  save = TRUE,
  part = c("all", "setup", "body", "data"),
  statistics = NULL,
  methods = NULL,
  dir = ".",
  codelists = NULL,
  data = NULL
)
```

## Arguments

- spec:

  An
  [`tfl_ard_spec()`](https://ichirio.github.io/tflspec/reference/tfl_ard_spec.md),
  or a study of the YAML spec
  ([`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md)):
  its data catalog and its reports' `ard.analysis_data` /
  `ard.analyses`, the reports in the TOC's order, its code lists the
  reports' own (when `codelists` is `NULL`).

- output_id:

  Only these outputs' analyses; `NULL` for all.

- save:

  `FALSE` leaves out the final `save_ard()` and `collect_ard()`. For one
  report's `"body"`, `TRUE` ends it in `save_ard(ard, ...)` (`ard` into
  the report's own file, with the definition's fingerprint), `FALSE` in
  `ard`.

- part:

  `"all"` (the whole program), `"setup"`, `"body"` or `"data"` (one
  report's data part).

- statistics, methods:

  The catalogs
  ([`tfl_ard_statistics()`](https://ichirio.github.io/tflspec/reference/tfl_ard_statistics.md),
  [`tfl_ard_methods()`](https://ichirio.github.io/tflspec/reference/tfl_ard_methods.md))
  to use instead of the current ones: a data frame, or the path of its
  part file (`ard_statistics.yml`, `ard_methods.yml`:
  [`tfl_read_ard_methods()`](https://ichirio.github.io/tflspec/reference/tfl_read_ard_methods.md)),
  the whole catalog.

- dir:

  The study folder: the fingerprints saved with the ARD
  ([`tfl_ard_spec_hash()`](https://ichirio.github.io/tflspec/reference/tfl_ard_spec_hash.md))
  read the study's own function files from it.

- codelists:

  The reports' code lists: a table definition (its `codelists` sheet) or
  a data frame with `output_id`, `variable`, `value`, `label` and
  `order`. A code list is a report's: every row names its report (a
  blank `output_id` stops). A report's rows of the variables its
  analyses read (`by`, `strata`, `variables`, and the names in `args`,
  `code` and `post`) count: the program writes them at its head, codes
  only (`cl_sex <- c("F", "M")`: no label is the ARD's, so a label-only
  change leaves the program and its fingerprint as they were), and puts
  them on the data the analyses read (`set_levels(SEX = cl_sex)`): each
  column a factor of the codes in the list's order – the ARD holds
  `"F"`, not `"Female"`, and counts a level no record has (`n = 0`). The
  factor is made after the analysis's filter, and its levels are
  narrowed to the values the filter's simple conditions leave. A value
  the list does not have (not NA) stops the program. An analysis's
  `where` on such a column is written in codes: a label stops it here
  (write `"F"` for `"Female"`). The labels are applied by the report's
  table plan (`plan_labels`), not in the ARD. In the study's program,
  each report's part reads its data again with its own. `NULL`
  (default): the data as read.

- data:

  For `part = "data"`: the analysis data to make (their `data_id`s; the
  data they are made from come too); `NULL`: all the report's.

## Value

The code, one element per line.

## Details

The data comes in three stages: the denominator (ADSL filtered to the
analysis set), the target subjects (the records joined to it), the
target records (the report's `where`, a
[`filter()`](https://rdrr.io/r/stats/filter.html) after the join). The
join is `inner_join()` when the records take ADSL columns – the `add`
columns, and the by / strata of the analyses that have a denominator
(their own or their method's: the denominator counts by them) – the ADSL
value replacing the record's, else `semi_join()`. In ADaM, columns
copied from ADSL should hold the same values, so they are aligned to the
denominator's ADSL values. A column the population's `derive` makes is
not taken: a record's TRTA or APERIOD is its own (a crossover's differs
by record). The analyses reading the same data share one object, which
takes the union of the ADSL columns they need.

The formats (the method's and the row's `formats`, over each statistic's
default in
[`tfl_ard_statistics()`](https://ichirio.github.io/tflspec/reference/tfl_ard_statistics.md))
are in the cards call itself, its `fmt_fun` argument, where a reader
sees them next to the statistics:
`fmt_fun = everything() ~ modifyList(fmt_default, list(mean = 2L))`, a
variable's own (`BMIBL:sd=3`) with its own list. An integer is that many
decimals, `xx.x%` is `label_round(1, scale = 100)`, `xx.x*1000` is
`label_round(1, scale = 1000)`, `4s` (significant digits) is
`function(x) dplyr::na_if(rtfreporter::fmt_signif(x, 4L), "")` and
`pvalue` the program's `fmt_pvalue()` (`<0.001`, or 3 decimals by the
study's rounding); a parameter's own (`PARAMCD:AUC:mean=2`, a nested key
of the YAML's `formats`, when the analysis's `by` has PARAMCD) is set
after the format step, `cards::update_ard_fmt_fun(filter = )` on that
parameter's rows (see
[`tfl_formats()`](https://ichirio.github.io/tflspec/reference/tfl_formats.md));
[`cards::apply_fmt_fun()`](https://pharmaverse.github.io/cards/reference/apply_fmt_fun.html)
then fills `stat_fmt`. What takes no `fmt_fun` gets the same formats
after the call, from `fmt_ard()`: cardx's tests, CIs and models,
[`cards::ard_stack_hierarchical()`](https://pharmaverse.github.io/cards/reference/ard_stack_hierarchical.html),
a study's own function, `custom` code, `ard_pairwise()`, `ard_stack()`'s
own rows (the by counts, the total N), an analysis whose `args` gives
`fmt_fun` or whose `post` changes the ARD, a variable's own format for
`ard_hierarchical()` or `ard_tabulate_rows()`. `stat_fmt` is the same
either way.

The functions the program calls – `set_levels()`, `tag_ard()`,
`fmt_ard()`, `keep_stats()`, `fmt_pvalue()`, `save_ard()`,
`collect_ard()` – are
[`tfl_helpers_code()`](https://ichirio.github.io/tflspec/reference/tfl_helpers_code.md)'s:
the whole program (`part = "all"`) carries the ones it calls, and a
study keeps them in a file of its own, so its programs run without
tflspec.

`part` gives a piece of it instead, for a program layout of one's own
(tflplanner writes one program per output that sources a shared setup):
`"setup"` is what every piece starts with –
[`library(cards)`](https://github.com/pharmaverse/cards),
[`library(dplyr)`](https://dplyr.tidyverse.org), the computed statistics
the analyses use (`tfl_stats`) and each statistic's format
(`fmt_default`); `"body"` is the analyses of `output_id`, starting with
`report_id <- "..."` and its code lists (`cl_<variable>`), and ending in
`ard <- ...` and, for one report with `save = TRUE`,
`save_ard(ard, report_id, ...)`. `"data"` is one report's data alone:
the datasets, the analysis sets and the analysis data it reads
(`ard.analysis_data`, each made once under its `data_id`), what a
figure's or a listing's program starts with before its own steps read
them by name.
