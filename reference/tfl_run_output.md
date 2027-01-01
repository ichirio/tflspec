# Build a report's RTF from its YAML file

One line to make a report's RTF from the study's files: the report read
from `spec/outputs/`, its ARD built, its content run, its RTF written
where
[`tfl_report_path()`](https://ichirio.github.io/tflspec/reference/tfl_report_path.md)
says. A report whose content makes several objects has them on its pages
as its `page: layout:` places them (see
[`tfl_read_output()`](https://ichirio.github.io/tflspec/reference/tfl_read_output.md),
"Several objects in one report").

## Usage

``` r
tfl_run_output(output, dir = ".", overwrite = TRUE, layout = NULL)
```

## Arguments

- output:

  A report's id, its YAML file, or a
  [`tfl_output()`](https://ichirio.github.io/tflspec/reference/tfl_r.md).

- dir:

  The study folder.

- overwrite:

  Write over an RTF already there.

- layout:

  The study's folders
  ([`tfl_study_layout()`](https://ichirio.github.io/tflspec/reference/tfl_study_layout.md)),
  `NULL`: the default layout. The RTF goes to `settings: output_path`
  when the study names one, else to the layout's `tfl` folder; the ARD a
  report reads is in the layout's `ard` folder.

## Value

The RTF's path, invisibly.

## See also

[`tfl_report()`](https://ichirio.github.io/tflspec/reference/tfl_report.md),
[`tfl_content_run()`](https://ichirio.github.io/tflspec/reference/tfl_content_run.md)
