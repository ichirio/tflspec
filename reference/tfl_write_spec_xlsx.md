# Write the flat view of a study's YAML spec as a workbook

Reads the study's YAML spec
([`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md),
[`tfl_read_outputs()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md);
the files as written, not layered) and writes the parts that are rows to
`path`: `toc`, `datasets`, `populations`, `analysis_data`, `analyses`,
`codelists`, `tokens`, `header`, `footer`, `titles`, `footnotes`,
`page`, `report`, `listing_cols`, and `_not_in_xlsx` (what the workbook
does not hold: `content:`, `!r` values, nested calls, a figure's plot,
the data catalog's `groups`). Lists are written `a | b`; R text as it is
(the columns that hold R are known). A band's `line` is its YAML key: a
line number, or `first 4` / `last 1` for an entry of the `first:` /
`last:` block (`first` with `(none)` for the block's own `!unset`); a
line key of any other form stops. The workbook is a view for Excel.

## Usage

``` r
tfl_write_spec_xlsx(dir, path)
```

## Arguments

- dir:

  The study folder (or its `spec/`).

- path:

  The workbook to write.

## Value

Invisibly, a list: `path`, `sheets` (the names written), `not_in_xlsx`
(a data frame: `output`, `part`, `reason`).

## Examples

``` r
d <- tempfile("study")
dir.create(d)
file.copy(system.file("extdata", "spec-yaml", package = "tflspec"), d,
          recursive = TRUE)
#> [1] TRUE
f <- tempfile(fileext = ".xlsx")
tfl_write_spec_xlsx(file.path(d, "spec-yaml"), f)
openxlsx::getSheetNames(f)
#> [1] "analysis_data" "analyses"      "codelists"     "tokens"       
#> [5] "titles"        "footnotes"     "_not_in_xlsx" 
unlink(c(d, f), recursive = TRUE)
```
