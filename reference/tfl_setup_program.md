# A study's setup program

The text of one of the setup programs every program of a study runs
first, from values alone: the study's fields and spec, its ARD
definition, the company's inputs, the folder layout and the date.
Nothing is read from a file, an option or a home, and nothing is
written.

## Usage

``` r
tfl_setup_program(
  file,
  meta = list(),
  study = NULL,
  ard = NULL,
  setup = NA_character_,
  standards = list(),
  attached = character(),
  study_code = TRUE,
  fig_libs = character(),
  layout = tfl_study_layout(),
  date = Sys.Date(),
  generator = NULL,
  series_fns = NULL
)
```

## Arguments

- file:

  Which program: `"study_setup"`, `"company_setup"`, `"study_user"`,
  `"study_helpers"` or `"fig_setup"`.

- meta:

  The study's fields (study.yml's): a list with `study_id`, `title`,
  `short_title`, `compound`, `phase` and `description`; one left out is
  `NA`.

- study:

  The study's spec
  ([`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md)),
  or a table or report spec of the sheets: `study_setup.R`'s rounding
  and data (its common section) and the reports' font, tokens, header
  and footer (its page section). `NULL`: none.

- ard:

  The study's ARD definition
  ([`tfl_ard_spec()`](https://ichirio.github.io/tflspec/reference/tfl_ard_spec.md)):
  the ARD section of `study_setup.R`. `NULL`: none (the section says
  so).

- setup:

  The study's own setup code (a string; lines joined by `"\n"`), written
  once in `study_setup.R` after the company's code. `NA` or `NULL`:
  none.

- standards:

  The company's inputs: a list with any of `about`, `setup_code` (a data
  frame or the path of its part file,
  [`tfl_read_setup_code()`](https://ichirio.github.io/tflspec/reference/tfl_read_code_templates.md)),
  `figure_settings`, `figure_colours` and `figure_markers`, the company
  standards' tables, and `ard_statistics` and `ard_methods`, the ARD
  catalogs (as
  [`tfl_ard_program()`](https://ichirio.github.io/tflspec/reference/tfl_ard_program.md)
  takes them, a data frame or the path of its part file:
  `study_setup.R`'s `tfl_stats` and `fmt_default`). One left out is
  tflspec's own
  ([`tfl_builtin_standards()`](https://ichirio.github.io/tflspec/reference/tfl_builtin_standards.md),
  [`tfl_fig_style()`](https://ichirio.github.io/tflspec/reference/tfl_fig_style.md),
  [`tfl_ard_statistics()`](https://ichirio.github.io/tflspec/reference/tfl_ard_statistics.md),
  [`tfl_ard_methods()`](https://ichirio.github.io/tflspec/reference/tfl_ard_methods.md)).

- attached:

  The packages the study's setup files attach
  ([`tfl_setup_values()`](https://ichirio.github.io/tflspec/reference/tfl_setup_values.md)):
  the ARD and page sections of `study_setup.R` and the figure setup call
  them without `pkg::`.

- study_code:

  `TRUE` (the default): the figure setup as a study's programs have it –
  the folders through `study_setup.R`'s variables, `attached` without
  `pkg::`
  ([tflspec_code_options](https://ichirio.github.io/tflspec/reference/tflspec_code_options.md)).
  `FALSE`: as tflspec writes code on its own. (`study_setup.R` is always
  the study's: its rounding is set once, in its common section.)

- fig_libs:

  The packages the study's designed figures use: `fig_setup.R` attaches
  ggplot2, patchwork and dplyr, then these.

- layout:

  The study's folders
  ([`tfl_study_layout()`](https://ichirio.github.io/tflspec/reference/tfl_study_layout.md)).
  A report's RTF goes to the folder its `settings: output_path` names;
  the layout's `tfl` folder is the one only when the study names none
  (the setting wins over the layout). The ARD files of the reports go to
  the layout's `ard` folder.

- date:

  The date the banner says (and `company_setup.R`'s copy date).

- generator:

  What made the program, as its banner's `Generated` line says it.
  `NULL`: `"tflspec"` and its version.

- series_fns:

  The series whose own R functions the study's programs call
  ([`tfl_series_read()`](https://ichirio.github.io/tflspec/reference/tfl_series_dir.md)):
  the names of the study's copies (`spec/series/<series>/`). `NULL` (the
  default): every copy in `study`'s folder whose `series.yml` names a
  `package:`. `study_setup.R` loads them in its common section, after
  the company's and the study's setup code: a copy with `R/` by
  [`source()`](https://rdrr.io/r/base/source.html) of its files
  (sorted), one without by `library(<package>)`; two series with a
  function of one name stop. `record_report()`'s fingerprint then has
  the md5s of the `R/` files too.

## Value

The program, one element per line (an element may hold more than one
line).

## Details

- `study_setup`: `programs/study_setup.R`, the one setup every ARD and
  report program of the study sources first. It runs the company's code
  (`company_setup.R`) first and the user's code (`study_user.R`) last,
  once per program run, and is written in three sections, each starting
  with a line of its own (`# ==== common: ...`, `# ==== ARD: ...`,
  `# ==== page: ...`):

  - common, what every program uses: the company's code, the study's own
    setup code (`setup`), the study's folders (`path_adam` ...: the
    `layout`) and fields (`study_id`, `study_title` ...: `meta`), its
    rounding (once, for every program) and data
    ([`tfl_study_setup_code()`](https://ichirio.github.io/tflspec/reference/tfl_study_setup_code.md)
    of `study`) and the helpers (`study_helpers.R`);

  - ARD, what the ARD programs use (from `ard`, the study's ARD
    definition, and the ARD catalogs of `standards`):
    [`library()`](https://rdrr.io/r/base/library.html) of what the
    study's setup does not attach, the study's own analysis functions
    (its key `source`), the statistics cards does not compute
    (`tfl_stats`) and each statistic's format (`fmt_default`), and the
    files each ARD is recorded with (option `tflspec.ard_sources`);

  - page, what the report programs use: the reports' font, tokens,
    header and footer
    ([`tfl_report_setup_code()`](https://ichirio.github.io/tflspec/reference/tfl_report_setup_code.md)
    of `study`), `record_report()`, which records a report as made with
    the fingerprint of the study's setup in `report_status.csv`, and
    `report_content()` and `report_data()`, the checks of a report's own
    code (its content as rtfreporter takes it, its data a data frame).

  An ARD records the md5 of the common and ARD sections only
  (`save_ard()` of `study_helpers.R`), a report the whole file: a change
  of the page (the font, a header) does not mark the ARDs outdated.

- `company_setup`: `programs/company_setup.R`, a seed: the company's
  setup code (`standards$setup_code`, `{STUDY_ID}` filled in), with two
  lines that say which standards (`standards$about`) and when.

- `study_user`: `programs/study_user.R`, a seed: a comment that says
  what goes there.

- `study_helpers`: `programs/study_helpers.R`:
  [`tfl_helpers_code()`](https://ichirio.github.io/tflspec/reference/tfl_helpers_code.md)
  under a banner.

- `fig_setup`: `programs/tfl/fig_setup.R`: the study's setup, the
  packages the figures use, the figure style and its helpers
  ([`tfl_fig_setup_code()`](https://ichirio.github.io/tflspec/reference/tfl_fig_setup_code.md)
  of the company's figure style) and `fig_sized()`.

A seed is written when the study is made and never again; the others are
written again whenever they change.

## See also

[`tfl_study_layout()`](https://ichirio.github.io/tflspec/reference/tfl_study_layout.md),
[`tfl_setup_values()`](https://ichirio.github.io/tflspec/reference/tfl_setup_values.md),
[`tfl_ard_program()`](https://ichirio.github.io/tflspec/reference/tfl_ard_program.md)

## Examples

``` r
meta <- list(study_id = "ABC-1", title = "A study of Drug X")
head(tfl_setup_program("study_setup", meta = meta), 12)
#>  [1] "# ============================================================================"
#>  [2] "#  Program    : programs/study_setup.R"                                        
#>  [3] "#  What every ARD and report program of the study starts with (fig_setup.R"    
#>  [4] "#  sources it too).  tflplanner writes it on every save: do not edit it."      
#>  [5] "#  The company's code is in company_setup.R and yours in study_user.R:"        
#>  [6] "#  this file runs them, the company's first and yours last."                   
#>  [7] "#  Its sections: common (every program), ARD (the ARD programs), page"         
#>  [8] "#  (the report programs).  An ARD records the md5 of the common and ARD"       
#>  [9] "#  sections, a report the whole file's."                                       
#> [10] "#  Generated  : tflspec 0.0.24.9239, 2027-01-01"                               
#> [11] "# ============================================================================"
#> [12] ""                                                                              
tfl_setup_program("company_setup", meta = meta)
#>  [1] "# The company's code (programs/company_setup.R): copied from the company"                                  
#>  [2] "# standards (tflplanner draft standards 0.1 of 2026-09-27) on 2027-01-01.  The study's own now: tflplanner"
#>  [3] "# never writes it again.  Every program runs it first (study_setup.R)."                                    
#>  [4] ""                                                                                                          
#>  [5] "library(cards)"                                                                                            
#>  [6] "library(dplyr)"                                                                                            
#>  [7] "library(rtfreporter)"                                                                                      
#>  [8] "options(warn = 1)"                                                                                         
#>  [9] "days_per_week <- 7"                                                                                        
#> [10] "days_per_month <- 30.4375"                                                                                 
#> [11] "days_per_year <- 365.25"                                                                                   
```
