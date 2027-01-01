# The fields of study.yml

The definitions of the fields a study.yml holds – its name, type and
label – and which of them are tokens. A field marked `token: true` in
`inst/spec/study_fields.yml` is the token `STUDY_<FIELD upper-cased>` of
the study: `study_id` gives `{STUDY_ID}`, `title` `{STUDY_TITLE}`, and a
key `study_x` would give `STUDY_X`. Only a marked field is a token,
whatever its value is: the maps (`tokens:`, `settings:` ...), R code
(`setup:`) and file bookkeeping fields (`spec_version`, `created`,
`updated`, which are not study facts) are not marked and make no token.
Screens use the same mark for the tokens they offer to insert.

## Usage

``` r
tfl_study_fields()
```

## Value

A data frame, one row a field in the order a file writes them: `key`,
`type` (`"text"`, `"integer"`, `"map"`, `"code"` or `"timestamp"`),
`label_en`, `label_ja`, `token` (is it a token?) and `token_name`
(`"STUDY_ID"` ...; `NA` when it is not one).

## See also

[`tfl_report_tokens()`](https://ichirio.github.io/tflspec/reference/tfl_report_tokens.md)
(the tokens a report prints),
[`tfl_arg_defs()`](https://ichirio.github.io/tflspec/reference/tfl_arg_defs.md)
(the definitions of the functions' arguments)

## Examples

``` r
f <- tfl_study_fields()
f[f$token, c("key", "token_name", "label_en")]
#>           key        token_name    label_en
#> 2    study_id          STUDY_ID    Study ID
#> 3       title       STUDY_TITLE       Title
#> 4 short_title STUDY_SHORT_TITLE Short title
#> 5    compound    STUDY_COMPOUND    Compound
#> 6       phase       STUDY_PHASE       Phase
#> 7 description STUDY_DESCRIPTION Description
```
