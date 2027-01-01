# The code of a report's document, from its definition

Writes the rtfreporter calls a report definition stands for – the page,
the running header and footer, the content, the titles and footnotes –
as `doc <- rtf_document(...)` and one `doc <- rtf_*(doc, ...)` a step:
what
[`tfl_report()`](https://ichirio.github.io/tflspec/reference/tfl_report.md)
does, as a program that needs only rtfreporter. The document says its
file, `rtf_document(file = )` –
[`tfl_report_path()`](https://ichirio.github.io/tflspec/reference/tfl_report_path.md)'s
path – so `generate_rtfreport(doc)` writes it.

## Usage

``` r
tfl_report_code(
  spec,
  output_id = NULL,
  content = "content",
  doc = "doc",
  setup = FALSE,
  study = NULL,
  tokens = NULL
)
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

  The name of the report's content in the program: a plan
  ([`tfl_table_code()`](https://ichirio.github.io/tflspec/reference/tfl_table_code.md)),
  `rtftable` pages
  ([`tfl_listing_code()`](https://ichirio.github.io/tflspec/reference/tfl_listing_code.md))
  or the figures.

- doc:

  The name the document is assigned to.

- setup:

  `TRUE`: the program runs after the study's setup code
  ([`tfl_report_setup_code()`](https://ichirio.github.io/tflspec/reference/tfl_report_setup_code.md)),
  so it leaves out what that defines: the study's tokens (rtfreporter
  fills from the document's first, then
  `options(rtfreporter.tokens = )`), and the study's header and footer,
  said by name (`header_standard`, `footer_standard`; a line the
  report's tokens leave empty, a blank `<{OUTPUT_POPULATION}>`, is left
  out when the file is written) – unless the report has its own, written
  here as before. `FALSE` (default): the program stands alone. For a
  YAML report, the study's are the page of its copy of the series
  (`page_standard.yml`), the report's the page of its template's chain
  and its own: give the report as read
  ([`tfl_read_output()`](https://ichirio.github.io/tflspec/reference/tfl_read_output.md))
  and its `study`.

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

The code, one element per line.

## Examples

``` r
spec <- tfl_read_table_spec(
  system.file("extdata", "ard-spec", c("report.xlsx", "study.xlsx"),
              package = "tflspec"), output_id = "DM")
cat(tfl_report_code(spec, content = "plan"), sep = "\n")
#> doc <- rtf_document(program = "C:/study/tfl/DM", file = "output/DM.rtf") |>
#>   rtf_section(
#>     header = rtf_header(
#>       list(
#>         c(l = "Example Pharma", r = "Clinical Study Report"),
#>         c(l = "Study XYZ-ONC-01", r = "Page {PAGE} of {TOTAL_PAGES}"),
#>         c(c = ""),
#>         c(c = "Table 14.1.2"),
#>         c(c = "Demographics and Baseline Characteristics"),
#>         c(c = "Safety Population")
#>       )
#>     ),
#>     footer = rtf_footer(
#>       list(
#>         c(l = "SD: standard deviation; Min: minimum; Max: maximum; ECOG: Eastern Cooperative Oncology Group."),
#>         c(l = "{PROGRAM}       Generated on: {DATETIME}")
#>       )
#>     )
#>   ) |>
#>   rtf_tables(plan)
```
