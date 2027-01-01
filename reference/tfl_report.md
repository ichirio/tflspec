# Build a report's RTF document from its definition

`tfl_report()` is the document half of a report definition: the page,
the running header and footer, the titles and footnotes, and the table's
pages — an
[`rtfreporter::table_plan()`](https://ichirio.github.io/rtfreporter/reference/table_plan.html)
or anything
[`rtfreporter::rtf_tables()`](https://ichirio.github.io/rtfreporter/reference/rtf_tables.html)
takes — in one
[`rtfreporter::rtf_document()`](https://ichirio.github.io/rtfreporter/reference/rtf_document.html)
ready for
[`rtfreporter::generate_rtfreport()`](https://ichirio.github.io/rtfreporter/reference/generate_rtfreport.html).
The document carries its program, so `{PROGRAM}` needs nothing more, and
its file
([`tfl_report_path()`](https://ichirio.github.io/tflspec/reference/tfl_report_path.md):
`rtf_document(file = )`), so `generate_rtfreport(doc)` writes there; a
path given to it wins. A YAML report's file needs its `study`.

## Usage

``` r
tfl_report(spec, output_id = NULL, content, study = NULL, tokens = NULL)
```

## Arguments

- spec:

  A report definition
  ([`tfl_read_table_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_table_spec.md))
  narrowed to one report; or a report of the YAML spec
  ([`tfl_output()`](https://ichirio.github.io/tflspec/reference/tfl_r.md),
  resolved:
  [`tfl_resolve_output()`](https://ichirio.github.io/tflspec/reference/tfl_resolve_output.md)),
  its `page:` the calls – `rtf_page`, `rtf_style`, `rtf_document`,
  `rtf_tables` / `rtf_figures`, `rtf_titles`, `rtf_footnotes`, each its
  arguments, and the lines of `header`, `footer`, `titles` and
  `footnotes` (the report's `tokens` are its top-level `tokens:`, not
  part of `page:`).

- output_id:

  The report, when `spec` still defines several.

- content:

  The report's content: an
  [`rtfreporter::table_plan()`](https://ichirio.github.io/rtfreporter/reference/table_plan.html)
  or `rtftable` pages for a table or listing, figures for a
  `type = figure` report. A YAML report that places several objects
  (`page: layout:`): its objects by name
  ([`tfl_content_run()`](https://ichirio.github.io/tflspec/reference/tfl_content_run.md)),
  each the layout places checked before anything is rendered (class
  `tfl_page_layout`).

- study:

  For a YAML report: the study
  ([`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md)),
  for its program (the TOC's `program`, else `settings: program`, in
  `settings: program_dir`). A report's titles and footnotes print where
  they are written: `page: titles` above the table, `page: footnotes`
  below it, `page: header` / `page: footer` in the running header and
  footer (no setting moves them).

- tokens:

  A named list of text, `list(OUTPUT_SECTION = "Demographics")`: tokens
  of a YAML report's own layer, the same layer as its top-level
  `tokens:` (the two together are the report's tokens, over study.yml's
  and options.yml's). A name in both the report's `tokens:` and
  `tokens =` stops, naming the token and the report. For a YAML report
  ([`tfl_output()`](https://ichirio.github.io/tflspec/reference/tfl_r.md))
  only.

## Value

An
[`rtfreporter::rtf_document()`](https://ichirio.github.io/rtfreporter/reference/rtf_document.html).

## Details

    spec <- tfl_read_table_spec(c("report.xlsx", "tables.xlsx"), output_id = id)
    plan <- ard |> normalize_ard() |> tfl_table_plan(spec)
    generate_rtfreport(tfl_report(spec, content = plan))   # to tfl_report_path(spec)

## The table engine

The ARD functions and the plan are rtfreporter's:
[`help("ard-tables", package = "rtfreporter")`](https://ichirio.github.io/rtfreporter/reference/ard-tables.html).

## See also

[`tfl_read_table_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_table_spec.md),
[`tfl_report_path()`](https://ichirio.github.io/tflspec/reference/tfl_report_path.md)

## Examples

``` r
spec <- tfl_table_spec(
  report = data.frame(output_id = "T-14-1-1", type = "table"),
  titles = data.frame(output_id = "T-14-1-1", line = "1",
                      center = "Demographics"),
  footnotes = data.frame(output_id = NA, line = "1", left = "Safety set."))
pages <- rtfreporter::as_rtftables(data.frame(Item = "Age", Value = "75.1"))
doc <- tfl_report(spec, content = pages)
f <- tempfile(fileext = ".rtf")
rtfreporter::generate_rtfreport(doc, f, overwrite = TRUE)
file.exists(f)
#> [1] TRUE
unlink(f)
```
