# A study's ARD program

The text of one output's ARD program (`programs/ard/<output_id>.R`),
from values alone: the study's ARD definition, the company's ARD
catalogs, the layout and the date. Nothing is written. The program
sources the study's setup (`study_setup.R`,
[`tfl_setup_program()`](https://ichirio.github.io/tflspec/reference/tfl_setup_program.md):
its ARD section holds the statistics and formats), runs its analyses
([`tfl_ard_code()`](https://ichirio.github.io/tflspec/reference/tfl_ard_code.md))
and puts its rows into the study ARD with its definition's fingerprint.

## Usage

``` r
tfl_ard_program(
  spec,
  output_id,
  standards = list(),
  dir = ".",
  codelists = NULL,
  attached = character(),
  study_code = TRUE,
  layout = tfl_study_layout(),
  date = Sys.Date(),
  generator = NULL
)
```

## Arguments

- spec:

  The study's ARD definition
  ([`tfl_ard_spec()`](https://ichirio.github.io/tflspec/reference/tfl_ard_spec.md)).
  Its element `figures` (the ids of the reports that are figures) keeps
  a figure's model or value that no item making an ARD reads out of the
  program.

- output_id:

  The output.

- standards:

  The company's inputs: a list with any of `ard_statistics` and
  `ard_methods` (the catalogs, see
  [`tfl_ard_statistics()`](https://ichirio.github.io/tflspec/reference/tfl_ard_statistics.md),
  [`tfl_ard_methods()`](https://ichirio.github.io/tflspec/reference/tfl_ard_methods.md):
  a data frame, or the path of its part file,
  [`tfl_read_ard_methods()`](https://ichirio.github.io/tflspec/reference/tfl_read_ard_methods.md));
  one left out is tflspec's own.

- dir:

  The study folder: the fingerprint recorded with the ARD reads the
  study's own analysis functions from it.

- codelists:

  The reports' code lists, as
  [`tfl_ard_code()`](https://ichirio.github.io/tflspec/reference/tfl_ard_code.md)
  takes them.

- attached, study_code:

  The study's code context, as
  [`tfl_setup_program()`](https://ichirio.github.io/tflspec/reference/tfl_setup_program.md)
  takes it.

- layout:

  The study's folders
  ([`tfl_study_layout()`](https://ichirio.github.io/tflspec/reference/tfl_study_layout.md)).
  A report's RTF goes to the folder its `settings: output_path` names;
  the layout's `tfl` folder is the one only when the study names none
  (the setting wins over the layout). The ARD files of the reports go to
  the layout's `ard` folder.

- date:

  The date the banner says.

- generator:

  What made the program, as its banner's `Generated` line says it.
  `NULL`: `"tflspec"` and its version.

## Value

The program, one element per line.

## See also

[`tfl_report_program()`](https://ichirio.github.io/tflspec/reference/tfl_report_program.md)

## Examples

``` r
sp <- tfl_ard_spec(list(
  datasets = data.frame(dataset = "ADSL", path = "data/adam/adsl.rds"),
  populations = data.frame(population_id = "SAF", dataset = "ADSL",
                           where = "SAFFL == \"Y\""),
  analyses = data.frame(output_id = "T1", analysis_id = "AGE",
                        method = "continuous", population_id = "SAF",
                        by = "TRT01A", variables = "AGE")))
head(tfl_ard_program(sp, "T1"), 8)
#> [1] "# ============================================================================"
#> [2] "#  Program    : programs/ard/T1.R"                                             
#> [3] "#  Output     : T1 -> output/ard/report/T1.rds"                                
#> [4] "#  Analyses   : AGE"                                                           
#> [5] "#  Generated  : tflspec 0.0.24.9239, 2027-01-01"                               
#> [6] "# ============================================================================"
#> [7] ""                                                                              
#> [8] "stopifnot(\"run it from the study folder\" = file.exists(\"study.yml\"))"      
```
