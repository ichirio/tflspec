# Make the study's ARD from its definition

Runs
[`tfl_ard_code()`](https://ichirio.github.io/tflspec/reference/tfl_ard_code.md)
from the study folder: the ARD is exactly what the code gives.

## Usage

``` r
tfl_build_ard(
  spec,
  dir = ".",
  output_id = NULL,
  save = TRUE,
  statistics = NULL,
  methods = NULL,
  codelists = NULL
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

- dir:

  The study folder (the code's working directory).

- output_id:

  Only these outputs' analyses; `NULL` for all.

- save:

  `FALSE` leaves out the final `save_ard()` and `collect_ard()`. For one
  report's `"body"`, `TRUE` ends it in `save_ard(ard, ...)` (`ard` into
  the report's own file, with the definition's fingerprint), `FALSE` in
  `ard`.

- statistics, methods:

  The catalogs
  ([`tfl_ard_statistics()`](https://ichirio.github.io/tflspec/reference/tfl_ard_statistics.md),
  [`tfl_ard_methods()`](https://ichirio.github.io/tflspec/reference/tfl_ard_methods.md))
  to use instead of the current ones: a data frame, or the path of its
  part file (`ard_statistics.yml`, `ard_methods.yml`:
  [`tfl_read_ard_methods()`](https://ichirio.github.io/tflspec/reference/tfl_read_ard_methods.md)),
  the whole catalog.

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

## Value

The ARD (with `output_id`, `analysis_id`, `population_id`), invisibly;
with `save`, also written to the study's `output/ard/` folder
(`output/ard/report/<report id>.rds`, as the program saves it).
