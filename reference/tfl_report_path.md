# Where a report's RTF file goes

`file.path(study$output_path, report$file)`, with `{output_id}` filled
(the file alone when the study says no `output_path`): the path
[`rtfreporter::generate_rtfreport()`](https://ichirio.github.io/rtfreporter/reference/generate_rtfreport.html)
writes to. For a report of the YAML spec
([`tfl_output()`](https://ichirio.github.io/tflspec/reference/tfl_r.md)):
its own `file` (its TOC entry's), else `study.yml`'s `settings: file`
(`"{output_id}.rtf"` when none says it), in `settings: output_path` as
it is written (a relative one from the working directory), else in
`output/tfl` (the study layout's folder for RTF files,
[`tfl_study_layout()`](https://ichirio.github.io/tflspec/reference/tfl_study_layout.md)).
The program that writes the file makes the folder when it is missing.

## Usage

``` r
tfl_report_path(spec, output_id = NULL, study = NULL, layout = NULL)
```

## Arguments

- spec:

  A report definition
  ([`tfl_read_table_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_table_spec.md))
  narrowed to one report; or a report of the YAML spec
  ([`tfl_output()`](https://ichirio.github.io/tflspec/reference/tfl_r.md)).

- output_id:

  The report, when `spec` still defines several.

- study:

  For a YAML report: the study
  ([`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md)),
  for its settings and TOC.

- layout:

  The study's folders
  ([`tfl_study_layout()`](https://ichirio.github.io/tflspec/reference/tfl_study_layout.md)),
  `NULL`: the default layout. A YAML report's RTF goes to
  `settings: output_path` when the study names one, else to the layout's
  `tfl` folder.

## Value

A single path.

## Details

The file is a pattern. Beside `{output_id}`, the parts of the report's
number fill it: `{type}` (`t`, `f`, `l`), `{num}` (`15.1.5.1`),
`{num:N}` (its first N levels joined: `{num:2}` is `151`), `{part}`
(`a`), `{part_no}` (`1`); and `{shell_code}`, the id written at the top
of the report's shell (its TOC entry's `shell_code`, which
`tflplanner::tfl_ai_prepare()` reads: a cell of the shell's first rows
in the form `t_dem_01` or `151_t_dem_01`, or `study.yml`'s
`ai: shell_code`, a regular expression). A part's entry is its number's.
`[ ... ]` is left out when a field in it is empty:
`[m{part_no}_]{shell_code}.rtf` is `m1_151_t_dem_01.rtf` for part a,
`151_t_dem_01.rtf` for a report with no parts.

## The table engine

The ARD functions and the plan are rtfreporter's:
[`help("ard-tables", package = "rtfreporter")`](https://ichirio.github.io/rtfreporter/reference/ard-tables.html).

## See also

[`tfl_report()`](https://ichirio.github.io/tflspec/reference/tfl_report.md)

## Examples

``` r
spec <- tfl_table_spec(
  study = c(output_path = "output/tfl"),
  report = data.frame(output_id = "T-14-1-1", type = "table"))
tfl_report_path(spec)
#> [1] "output/tfl/T-14-1-1.rtf"
# a report of the YAML spec needs its study
d <- system.file("extdata", "spec-yaml", package = "tflspec")
tfl_report_path(tfl_read_outputs(d)[["T-14-1-1"]],
                study = tfl_read_study_spec(d))
#> [1] "output/tfl/T-14-1-1.rtf"
```
