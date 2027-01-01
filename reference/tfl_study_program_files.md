# The files of a study's programs

Where each report's program, its RTF file and its ARD program go, from
values alone (no file is read), and what is wrong with their names: a
program named like a file the generator writes itself, two reports with
one program, an output id whose ARD program is a generated file's, two
output ids with one ARD program. Names are compared in lower case
(Windows and macOS keep one file for `T1.R` and `t1.R`). A report's
program is in the layout's `programs_tfl` and an ARD program in its
`programs_ard`: each is compared with its own folder's, and both with
every name in `reserved` (one rule for every folder of the programs).

## Usage

``` r
tfl_study_program_files(
  programs,
  rtf = NULL,
  reserved = character(),
  layout = tfl_study_layout()
)
```

## Arguments

- programs:

  A named character vector: a report's output id (the name) to its
  program's file name (`"t_14_1_1.R"`). `NA` for a report whose program
  is not known (its name is not checked; its ARD program's is). A report
  without an id (`NA` or `""`) is not checked.

- rtf:

  The reports' RTF files, named by output id the same way (`NULL`: not
  given).

- reserved:

  The file names the generator writes itself in the programs' folders
  (`study_setup.R`, `batch.R` ...).

- layout:

  The study's folders
  ([`tfl_study_layout()`](https://ichirio.github.io/tflspec/reference/tfl_study_layout.md)):
  `programs_tfl` and `programs_ard`.

## Value

A data frame, a row a report in the order of `programs`: `output_id`,
`program` (relative to the study folder), `rtf` and `ard_program`. Its
attribute `problems` is a list, one element a problem in the order
found: `id` (the report), `kind` (`"reserved"`, `"duplicate"`,
`"ard_reserved"` or `"ard_duplicate"`) and `args`, the values a message
names (the id and the name, or the first id, the second and the name).

## Examples

``` r
f <- tfl_study_program_files(c(T1 = "t1.R", T2 = "T1.R", T3 = "batch.R"),
                             reserved = "batch.R")
f
#>   output_id              program  rtf       ard_program
#> 1        T1    programs/tfl/t1.R <NA> programs/ard/T1.R
#> 2        T2    programs/tfl/T1.R <NA> programs/ard/T2.R
#> 3        T3 programs/tfl/batch.R <NA> programs/ard/T3.R
vapply(attr(f, "problems"), function(x) x$kind, "")
#> [1] "duplicate" "reserved" 
```
