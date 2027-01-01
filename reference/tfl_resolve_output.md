# A report folded on its template's chain

`tfl_resolve_output()` folds a report on its template's chain
(`template: {name: <series>/<template>}`: a report uses one template):
the template's definitions root to leaf, then the report's own blocks as
the last definition
([`tfl_template_resolve()`](https://ichirio.github.io/tflspec/reference/tfl_template_resolve.md)).
Data and analysis rows merge by `id`; content cards merge by the chain's
rules (a creator card by argument, a card with an `id:` replaces the
card of that id, any other card is added), then one call per verb, in
the verbs' order; the page is the chain's pages folded (a style's under
the layout's) under the report's `page:`, a band printing its `first`
lines, then the body lines (the report's, by number), then its `last`
lines. The study's page and content defaults are its copy of the series
(`spec/series/<series>/`). A report that names no template, or a
template that is not a series template (`<series>/<template>`), stops. A
`plan_digits(rounding = )` in a report's content (or an `!unset` of it)
stops, whatever its value (class `tflspec_rounding_arg`): the rounding
is set once, in `spec/options.yml` `rounding:`.

## Usage

``` r
tfl_resolve_output(output, study, provenance = FALSE, tokens = NULL)
```

## Arguments

- output:

  A `tfl_output` as read from its file.

- study:

  A `tfl_study_spec` (its folder: its copy of the series).

- provenance:

  `TRUE` to say where each content item's arguments come from: each item
  gets `arg_from` (a named character vector, one an argument: `"own"`,
  `"defaults"`, `"style:<name>"` or `"template:<name>"`) and `below`
  (the same verb's item with the report's own left out, `NULL` when none
  has it). `FALSE` (default): the items as they are.

- tokens:

  A named list of text (`list(OUTPUT_SECTION = "Demographics")`): tokens
  of the report's own layer, as its top-level `tokens:` (one name in
  both stops).

## Value

The `tfl_output`, resolved (attribute `resolved` = `TRUE`). Its
`$tokens` is the merged set: the report's `tokens:` and `tokens =`, then
study.yml's `tokens:` and the `STUDY_*` fields, then options.yml's
`tokens:`, the earlier winning, and for a token its page says that none
of them gives, the series copies' options.yml `tokens:`; its `$page`
carries no tokens. Its attribute `"from"` holds `page`: for each page
key, band, block and line, the definition that last set it, or
`"report"`
([`tfl_template_resolve()`](https://ichirio.github.io/tflspec/reference/tfl_template_resolve.md)).

## Examples

``` r
d <- system.file("extdata", "spec-yaml", package = "tflspec")
s <- tfl_read_study_spec(d)
out <- tfl_resolve_output(tfl_read_outputs(d)[["T-14-1-1"]], s)
vapply(out$content, function(it) it$fn, "")
#>  [1] "normalize_ard"      "table_plan"         "plan_cells"        
#>  [4] "plan_labels"        "plan_digits"        "plan_col_header"   
#>  [7] "plan_stub"          "plan_blanks"        "plan_paginate_rows"
#> [10] "plan_style"         "plan_cell_style"   
```
