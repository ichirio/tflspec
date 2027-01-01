# Read and write the code templates and the setup code part files

The code templates and the setup code of a company's standard
([`tfl_builtin_standards()`](https://ichirio.github.io/tflspec/reference/tfl_builtin_standards.md)'s
`code_templates` and `setup_code`) are part SPECs: one YAML file each,
`code_templates.yml` and `setup_code.yml`, with the SPEC's
`spec_version` and the rows as records, a row's keys the columns of the
data frame. The code is written as a literal block, its lines and
indentation as they are:

## Usage

``` r
tfl_read_code_templates(file)

tfl_write_code_templates(x, file)

tfl_read_setup_code(file)

tfl_write_setup_code(x, file)
```

## Arguments

- file:

  The part file (`code_templates.yml`, `setup_code.yml`).

- x:

  The rows: a data frame of the part's columns (as
  [`tfl_builtin_standards()`](https://ichirio.github.io/tflspec/reference/tfl_builtin_standards.md)
  gives them).

## Value

`tfl_read_code_templates()`: a data frame, `name`, `code`, `note`;
`tfl_read_setup_code()`: a data frame, `code` and `note`. The writers:
`file`, invisibly.

## Details

    spec_version: 3
    code_templates:
      - name: table_process
        code: |-
          data <- normalize_ard(ard)
        note: a table's normalization when it has none

`setup_code.yml` holds one row a line of R (`setup_code:`, each row its
`code` and `note`); a blank line of the program is a row `code: ""`.

The reader gives the data frame
[`tfl_builtin_standards()`](https://ichirio.github.io/tflspec/reference/tfl_builtin_standards.md)
has, and checks the file: its `spec_version`, the keys a row takes (a
closed list), a template's `name` (given, once, one of `table_data`,
`table_process`, `figure_plot`, `setup`), every row's `code` in
`setup_code.yml`, and the code itself, read and never run: no curly
quotes (R needs straight ones), and R that parses – a template's code
with its tokens (`{OUTPUT_ID}`, `{ARD}`, `{ARD_PROGRAM}`, `{PROGRAM}`,
`{STUDY_ID}`) read as names, the setup code's lines together with
`{STUDY_ID}` read as a name. The writer checks the same before it
writes.

A file is given where the program makers take the company's inputs,
`standards$code_templates` and `standards$setup_code` of
[`tfl_report_program()`](https://ichirio.github.io/tflspec/reference/tfl_report_program.md)
and
[`tfl_setup_program()`](https://ichirio.github.io/tflspec/reference/tfl_setup_program.md),
as its path in place of the data frame. The file is the whole part: a
template it does not give is none, as for a data frame without it.

The core series `tflspec_v1` has both beside its `series.yml` (the
standards are the series', none is tflspec's):
`file.path(tfl_series_dir("tflspec_v1"), "code_templates.yml")`.

## See also

[`tfl_read_ard_methods()`](https://ichirio.github.io/tflspec/reference/tfl_read_ard_methods.md),
the ARD parts.

## Examples

``` r
f <- tempfile(fileext = ".yml")
tfl_write_setup_code(data.frame(code = c("library(dplyr)", "", "options(warn = 1)"),
                                note = c("the data steps", NA, NA)), f)
cat(readLines(f), sep = "\n")
#> spec_version: 3
#> setup_code:
#>   - code: library(dplyr)
#>     note: the data steps
#>   - code: ''
#>   - code: options(warn = 1)
tfl_read_setup_code(f)
#>                code           note
#> 1    library(dplyr) the data steps
#> 2                             <NA>
#> 3 options(warn = 1)           <NA>

t <- tfl_read_code_templates(
  file.path(tfl_series_dir("tflspec_v1"), "code_templates.yml"))
t$name
#> [1] "table_data"    "table_process" "figure_plot"   "setup"        
```
