# The folder layout of a study

The folders of a study, relative to the study folder: its input data,
its SPEC, its programs and what they make. This is the default layout; a
function that takes a `layout` takes another one with the same keys (a
company's own folders). The study's setup program defines a variable for
each folder, `path_` and its key (`path_adam`), and the generated
programs name the folders through them.

## Usage

``` r
tfl_study_layout()
```

## Value

A named character vector of folders, relative to the study folder:
`adam`, `sdtm` and `other` (the input data), `spec`, `programs_ard`,
`programs_tfl`, `ard` (the study's working ARD), `tfl` (the working
reports), `ard_import` (ARDs made elsewhere), `toc_import`, `runs` (the
official runs), `logs_preview` and `docs`.

## See also

[`tfl_study_program_files()`](https://ichirio.github.io/tflspec/reference/tfl_study_program_files.md)

## Examples

``` r
tfl_study_layout()["adam"]
#>        adam 
#> "data/adam" 
names(tfl_study_layout())
#>  [1] "adam"         "sdtm"         "other"        "spec"         "programs_ard"
#>  [6] "programs_tfl" "ard"          "tfl"          "ard_import"   "toc_import"  
#> [11] "runs"         "logs_preview" "docs"        
```
