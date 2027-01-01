# A report's tokens

The values a report's header, footer, titles and footnotes fill their
`{TOKENS}` with – the study's, the report's own rows, and the report's
own tokens it says (`OUTPUT_LABEL` "Table 14.1.1" ...) – as
[`tfl_report_code()`](https://ichirio.github.io/tflspec/reference/tfl_report_code.md)
gives them to `rtf_document(tokens = )`: for a preview of the page.

## Usage

``` r
tfl_report_tokens(spec, output_id = NULL, study = NULL, tokens = NULL)
```

## Arguments

- spec:

  A report definition
  ([`tfl_read_table_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_table_spec.md))
  narrowed to one report; or a report of the YAML spec
  ([`tfl_output()`](https://ichirio.github.io/tflspec/reference/tfl_r.md)),
  as read or resolved.

- output_id:

  The report, when `spec` still defines several.

- study:

  For a YAML report as read: the study
  ([`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md)),
  its tokens and fields.

- tokens:

  A named list of text, `list(OUTPUT_SECTION = "Demographics")`: tokens
  of a YAML report's own layer, the same layer as its top-level
  `tokens:` (the two together are the report's tokens, over study.yml's
  and options.yml's). A name in both the report's `tokens:` and
  `tokens =` stops, naming the token and the report. For a YAML report
  ([`tfl_output()`](https://ichirio.github.io/tflspec/reference/tfl_r.md))
  only.

## Value

A named character vector (none: empty).

## Details

For a YAML report with its `study`, the set is the full resolved one:
the study's `tokens:` over options.yml's (a token the page says that
neither gives: its series copies' options.yml `tokens:`), and the
study's fields as the tokens `STUDY_<FIELD>` (`study_id` gives
`{STUDY_ID}`, `title` `{STUDY_TITLE}`, and so on): the fields marked
`token: true` in `inst/spec/study_fields.yml`
([`tfl_study_fields()`](https://ichirio.github.io/tflspec/reference/tfl_study_fields.md)).
Only a marked field is a token; file bookkeeping fields (`spec_version`,
`created`, `updated`) are not study facts and are not marked. A
`tokens:` name of study.yml that equals one of these stops.

## Examples

``` r
sp <- tfl_table_spec(
  report = data.frame(output_id = "T-14-1-1", type = "table"),
  header = data.frame(output_id = NA, line = "1", center = "{OUTPUT_LABEL}"))
tfl_report_tokens(sp, "T-14-1-1")
#>   OUTPUT_LABEL 
#> "Table 14.1.1" 
```
