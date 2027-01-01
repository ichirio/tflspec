# Where each field of a report's page comes from

`tfl_page_origins()` resolves a report's page as
[`tfl_resolve_output()`](https://ichirio.github.io/tflspec/reference/tfl_resolve_output.md)
does – the study's page settings (the set `style:` chooses) \< the
template's `page:` \< the report's `page:` – and says, for each resolved
field, which layer gave it: a call's argument (`rtf_page`
`margin_left_in`), a token, or a cell of a band's line. A band's lines
are numbered as the resolved page numbers them: the page settings'
`first` lines, the body (the template's and the report's lines), the
page settings' `last` lines.

## Usage

``` r
tfl_page_origins(output, study)
```

## Arguments

- output:

  A `tfl_output` as read from its file (not resolved).

- study:

  A `tfl_study_spec`.

## Value

A data frame, one row a resolved field: `key` (a band, a setting
function or `tokens`), `block` (`"first"`, `"body"` or `"last"` for a
band's line, else `NA`), `line` (the line's number in the resolved band,
else `NA`), `name` (the cell, `left` / `center` / `right`, or the
argument or token name), `value` (as text) and `origin` (`"style"`,
`"template"`, `"report"`, or `"study"` for a token of study.yml).

## Examples

``` r
d <- system.file("extdata", "spec-yaml", package = "tflspec")
s <- tfl_read_study_spec(d)
tfl_page_origins(tfl_read_outputs(d)[["T-14-1-1"]], s)
#>           key block line                  name
#> 1    rtf_page  <NA>   NA            paper_size
#> 2    rtf_page  <NA>   NA           orientation
#> 3    rtf_page  <NA>   NA         margin_top_in
#> 4    rtf_page  <NA>   NA      margin_bottom_in
#> 5    rtf_page  <NA>   NA        margin_left_in
#> 6    rtf_page  <NA>   NA       margin_right_in
#> 7   rtf_style  <NA>   NA                  font
#> 8   rtf_style  <NA>   NA font_size_half_points
#> 9  rtf_tables  <NA>   NA          auto_section
#> 10     tokens  <NA>   NA              STUDY_ID
#> 11     tokens  <NA>   NA               COMPANY
#> 12     tokens  <NA>   NA                STATUS
#> 13     tokens  <NA>   NA         ANALYSIS_TYPE
#> 14     tokens  <NA>   NA     OUTPUT_POPULATION
#> 15     header first    1                  left
#> 16     header first    1                 right
#> 17     header first    2                  left
#> 18     header first    2                 right
#> 19     header first    3                  <NA>
#> 20     header first    4                center
#> 21     header first    5                center
#> 22     header first    6                center
#> 23     footer  last    1                  left
#> 24     footer  last    2                center
#> 25     titles  body    1                center
#> 26     titles  body    2                center
#> 27  footnotes  body    1                  left
#>                                            value origin
#> 1                                         letter  style
#> 2                                      landscape  style
#> 3                                           0.75  style
#> 4                                           0.75  style
#> 5                                           0.75  style
#> 6                                           0.75  style
#> 7                                    Courier New  style
#> 8                                             18  style
#> 9                                           TRUE  style
#> 10                                     SAMPLE-01  study
#> 11                                 Sample Pharma  study
#> 12                                         DRAFT  study
#> 13                                Final Analysis  study
#> 14                           Safety Analysis Set report
#> 15                                     {COMPANY}  style
#> 16                                      {STATUS}  style
#> 17                          PROTOCOL: {STUDY_ID}  style
#> 18                  Page {PAGE} of {TOTAL_PAGES}  style
#> 19                                        list()  style
#> 20                                {OUTPUT_LABEL}  style
#> 21                                {OUTPUT_TITLE}  style
#> 22                         ({OUTPUT_POPULATION})  style
#> 23 {PROGRAM_FULL}       Generated on: {DATETIME}  style
#> 24                                   {BOOK_PAGE}  style
#> 25                                  Table 14.1.1 report
#> 26                   Demographic Characteristics report
#> 27                      SD = Standard Deviation. report
```
