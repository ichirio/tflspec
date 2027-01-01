# The closed list of choice sources

The 14 words a definition's `choices:` may use (an argument of a
template or of the function dictionary,
[`tfl_arg_defs()`](https://ichirio.github.io/tflspec/reference/tfl_arg_defs.md)'
`choices` column): where a pick's choices come from. This is the one
list; tflplanner and the AI kit read it here.

## Usage

``` r
tfl_choice_sources()
```

## Value

A data frame, one row a word, in the list's order:

- word:

  the word.

- brackets:

  `none` (written alone), `optional` or `required`.

- takes:

  what its brackets hold: `data` (a data row id or a study dataset),
  `variable`, `name` (a code list's), `object`, `kind` (one of the
  attribute `"kinds"`'s for that word), `arguments`; `NA` for none.

- free:

  a pick of this word also takes a value not in the list, unless the
  definition says otherwise.

- label_en, label_ja:

  the name of its group in a list of several.

- description:

  what it lists.

The attribute `"kinds"` is a list by word of the kinds its brackets take
(`objects`: data, ard, model, value, plot; `figure_style`: palette,
marker); the attribute `"old"` a named character vector, an old word and
what to write instead.

## Details

A `choices:` entry writes one word, with what it depends on in brackets
(`vars(adsl_sub)`, `levels(SEX)`, `levels(from_args(by))`,
`figure_style(palette)`);
[`levels()`](https://rdrr.io/r/base/levels.html) may name second the
data its variable's values are read from
(`levels(PARAMCD, from_args(from))`). Several separated by `", "` give
the list's groups in that order (`"objects(data), study_data"`). In the
brackets of `vars()`, [`levels()`](https://rdrr.io/r/base/levels.html)
and `columns()`, `from_args(<arg>)` names the value of another argument
of the card. `vars` and `columns` may also be written alone (the current
input's columns, the current content's). `fixed` is filled from the
definition's `values:` or its enum. An old word (`report_data`, `ard`,
`study_info`) stops with the word to write.

## See also

[`tfl_arg_defs()`](https://ichirio.github.io/tflspec/reference/tfl_arg_defs.md)

## Examples

``` r
tfl_choice_sources()$word
#>  [1] "vars"         "levels"       "codelist"     "columns"      "populations" 
#>  [6] "study_data"   "objects"      "stats"        "format_sets"  "styles"      
#> [11] "figure_style" "tokens"       "fixed"        "from_args"   
attr(tfl_choice_sources(), "kinds")$objects
#> [1] "data"  "ard"   "model" "value" "plot" 
```
