# How the generated programs name folders and packages

Three of the options the code makers read fit the code tflspec writes to
a study's setup file (such as tflplanner's `programs/study_setup.R`),
which defines the study's folders as variables and attaches the packages
every program uses; they are described below. A code context sets or
unsets all the options marked "Context" in the table "All the options
tflspec reads" at the end of this page, which lists every option with
its default.

## Details

- `tflspec.paths`: a named character vector, a variable for a folder,
  relative to the study folder –
  `c(path_adam = "data/adam", path_ard = "output/ard")`. A file under
  one of them is written through the variable:
  `readRDS(file.path(path_adam, "adsl.rds"))` instead of
  `readRDS("data/adam/adsl.rds")`. The folder that holds it most closely
  is the one used.

- `tflspec.attached`: the packages the setup attaches with
  [`library()`](https://rdrr.io/r/base/library.html) –
  `c("cards", "dplyr")`. Their functions are called without `pkg::` in
  the program, the code of the spec it carries included (only the code:
  a string or a comment keeps what it says), and an ARD program does not
  write [`library(cards)`](https://github.com/pharmaverse/cards) itself.
  A package not listed keeps its prefix (`cardx::`).

- `tflspec.study_setup`: `TRUE` when the study's setup file sets the
  study-wide options and reads the study's input data – today the
  rounding, `rtfreporter.rounding` and `cards.round_type`, the study's
  code lists by name (`study$codelists`) and its ADaM metadata
  (`study$adam_meta`), and the data catalog's datasets read when first
  used, in two environments: `study$adam_org` (as the file has them,
  with the `derive`) and `study$adam` (blanks as `NA`, and the levels of
  the code lists adam_meta maps to their variables unless study.yml's
  `settings: adam_levels` is `none`), and one object per dataset
  (`adsl`) that is its `study$adam`'s: the programs always read
  `study$adam`, written by
  [`tfl_study_setup_code()`](https://ichirio.github.io/tflspec/reference/tfl_study_setup_code.md)
  in the common section of `study_setup.R`
  ([`tfl_setup_program()`](https://ichirio.github.io/tflspec/reference/tfl_setup_program.md)).
  Its ARD section
  ([`tfl_ard_code()`](https://ichirio.github.io/tflspec/reference/tfl_ard_code.md))
  and page section
  ([`tfl_report_setup_code()`](https://ichirio.github.io/tflspec/reference/tfl_report_setup_code.md))
  then do not write the rounding again; their other options stay. The
  ARD, listing and figure programs do not read the files: a dataset's
  line becomes its steps on the object
  (`adsl <- adsl |> order_levels(...)`), and none when it has no step. A
  report's `plan_digits(rounding = )` that is the study's is left out of
  its program either way. tflspec's own runs of a program
  ([`tfl_build_ard()`](https://ichirio.github.io/tflspec/reference/tfl_build_ard.md)
  and the like) do not use the option: they read the files themselves,
  with the blanks as `NA` (`blank_as_na()`) and the levels of the code
  lists the study's ADaM metadata maps
  (`set_levels(SEX = adam_codes("CL.SEX"))`, after the program's own
  `study$adam_meta`), as `study$adam` has them.

Unset or `FALSE` (the default), the code is as it has always been:
literal paths, `pkg::` on every call, the rounding in each setup; a
program reads each dataset itself, with `blank_as_na()` after its
`derive` (a blank text value is `NA`, as in `study$adam`) and, for a
YAML study under `settings: adam_levels: define_xml` (or `define_spec`),
the levels of the code lists its ADaM metadata maps to the dataset's
variables (the program writes the rows it uses as `study$adam_meta`
first). The functions that write code read them:
[`tfl_ard_code()`](https://ichirio.github.io/tflspec/reference/tfl_ard_code.md),
[`tfl_build_ard()`](https://ichirio.github.io/tflspec/reference/tfl_build_ard.md),
[`tfl_table_code()`](https://ichirio.github.io/tflspec/reference/tfl_table_code.md),
[`tfl_report_code()`](https://ichirio.github.io/tflspec/reference/tfl_report_code.md),
[`tfl_report_setup_code()`](https://ichirio.github.io/tflspec/reference/tfl_report_setup_code.md),
[`tfl_listing_code()`](https://ichirio.github.io/tflspec/reference/tfl_listing_code.md),
[`tfl_read_data_code()`](https://ichirio.github.io/tflspec/reference/tfl_read_data_code.md)
and
[`tfl_fig_setup_code()`](https://ichirio.github.io/tflspec/reference/tfl_fig_setup_code.md).

## All the options tflspec reads

The table is the one list (`.tflspec_options` in the package source); a
test keeps it, the code and this page in step. "Context" marks the
options the code makers set from their own arguments, and unset
otherwise, while they write a program (a program's text never depends on
what a session has set). Nothing is read from an environment variable:
the batch runner sets `R_LIBS` for the child R it starts and puts it
back.

|  |  |  |  |
|----|----|----|----|
| Option | Context | Default | What it is |
| `tflspec.paths` | yes | unset: literal paths | Variables for the study's folders, so a path is written through one. |
| `tflspec.attached` | yes | unset: `pkg::` on every call | Packages the study's setup attaches; their calls lose the `pkg::`. |
| `tflspec.study_setup` | yes | unset (FALSE): each program sets and reads its own | The study's setup file sets the rounding and reads the data. |
| `tflspec.series_dir` | yes | unset: no extra series folder | Folders searched for template series before the packages' and tflspec's own. |
| `tflspec.series_packages` |  | unset: no company package | Company packages whose `inst/series` is searched; a package adds itself in `.onLoad()`. |
| `tflspec.series_fns` | yes | unset: no series functions | The functions of a report's template series; set per report, read by [`tfl_schema()`](https://ichirio.github.io/tflspec/reference/tfl_schema.md). |
| `tflspec.series_env` | yes | unset: no series functions | The environment that holds those functions while a report's code runs in a session; set per report. |
| `tflspec.fig_style` | yes | unset: the built-in figure style | The company's figure style ([`tfl_read_fig_style()`](https://ichirio.github.io/tflspec/reference/tfl_fig_style.md)). |
| `tflspec.ard_methods` | yes | unset: the built-in ARD methods | The company's ARD methods, on top of the built-in ones. |
| `tflspec.ard_statistics` | yes | unset: the built-in ARD statistics | The company's ARD statistics, on top of the built-in ones. |
| `tflspec.ard_args` | yes | unset: the built-in argument catalog | The company's hints for ARD function arguments. |
| `tflspec.ard_functions` |  | unset: the built-in function catalog | The company's rows of the ARD function catalog. |
| `tflspec.ard_passed_args` |  | unset: the built-in passed-argument catalog | The company's rows of the passed-argument catalog. |
| `tflspec.ard_model_args` |  | unset: the built-in model-argument catalog | The company's rows of the model-argument catalog. |
| `tflspec.ard_sources` |  | unset: no source files recorded | The setup files an ARD is built with (written by the study's setup, read by `save_ard()`). |
| `tflspec.ggplot2_version` | yes | unset: the installed ggplot2's major.minor | The ggplot2 version the figure code targets. |
| `tflspec.outputs_dir` | yes | unset: `spec/outputs` | The folder of the report files, relative to the study folder (the AI drafts). |
| `tflspec.fig_in_program` |  | unset (FALSE) | Internal: a figure's code is made as part of a program. |
| `rtfreporter.ard_pipe` | yes | `\|>` | The pipe the generated ARD code is written with (`%>%`, `\|>`, `rstudio`). |
| `rtfreporter.font_size_half_points` | yes | 18 | The font size a figure's page size is measured in. |
| `rtfreporter.font` |  | unset: rtfreporter's default font | The report font; the study's setup code sets it from the page sheet (`.page_options`). |
| `rtfreporter.font_lang` |  | unset | The language of each font slot; the study's setup code sets it from the page sheet. |
| `rtfreporter.rounding` |  | unset | The study's rounding; the study's setup code sets it. |
| `cards.round_type` |  | unset | The rounding of cards; the study's setup code sets it. |
| `tflplanner.run` |  | unset: a program always runs | Set by tflplanner for a run; the free-code section of a setup program runs once per run. |

## Examples

``` r
sp <- tfl_ard_spec(list(
  study = data.frame(key = "id", value = "USUBJID"),
  datasets = data.frame(dataset = "ADSL", path = "data/adam/adsl.rds"),
  populations = data.frame(population_id = "SAF", dataset = "ADSL",
                           where = "SAFFL == \"Y\""),
  analyses = data.frame(output_id = "T1", analysis_id = "AGE",
                        method = "continuous", population_id = "SAF",
                        by = "TRT01A", variables = "AGE")))
if (requireNamespace("cards", quietly = TRUE)) {
  old <- options(tflspec.paths = c(path_adam = "data/adam"),
                 tflspec.attached = "cards")
  cat(tfl_ard_code(sp, part = "body"), sep = "\n")
  options(old)
}
#> report_id <- "T1"
#> 
#> # ---- input data ----
#> adsl <- readRDS(file.path(path_adam, "adsl.rds")) |>
#>   blank_as_na() |>
#>   order_levels()
#> 
#> # ---- data ----
#> # adsl_sub: the subjects. population SAF
#> adsl_sub <- filter(adsl, SAFFL == "Y")
#> 
#> # ---- analyses ----
#> # AGE
#> .ard_age <- adsl_sub |>
#>   ard_or_none(
#>     ard_summary,
#>     by = TRT01A,
#>     variables = AGE,
#>     fmt_fun = everything() ~ fmt_default
#>   ) |>
#>   apply_fmt_fun() |>
#>   tag_ard(report_id, "AGE", population = "SAF")
#> 
#> ard <- .ard_age
#> # the report's ARD into its own file, with the fingerprint of its
#> # definition (tfl_ard_spec_hash())
#> save_ard(ard, report_id, definition = "22368d2217b54504bcea87e24b3b7914")
```
