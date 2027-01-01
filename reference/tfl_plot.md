# A plot of a figure's content: its name and its items

A figure of several plots (KM curves and the number at risk under them,
a forest plot and its text column) gives each one a name and its items:
in a report file `- km: [items]`. `tfl_plot()` is that entry.

## Usage

``` r
tfl_plot(
  name,
  items = list(),
  from = "own",
  input = NULL,
  form = c("short", "map")
)
```

## Arguments

- name:

  The plot's name (`km`; the code calls it `p_km`).

- items:

  Its items
  ([`tfl_item()`](https://ichirio.github.io/tflspec/reference/tfl_r.md)),
  the plot's first item first.

- from:

  Where it came from, as an item's: `"own"` or the template (the
  provenance). It is not the object the plot pipes from: that is
  `input`.

- input:

  The object the plot's calls pipe from (a content object's From), one
  object name, or `NULL` for none. In a report file it is the key
  `from:` of the map form `{name, from, calls}`; the R object calls it
  `input` because its field `from` already means the provenance.

- form:

  `"short"` (`- km: [calls]`, the default) or `"map"`
  (`{name, from, calls}`): the form a report file read it in, and writes
  it back in.

## Value

A `tfl_plot`: a
[`tfl_item()`](https://ichirio.github.io/tflspec/reference/tfl_r.md)
whose `fn` is the name, with `items`, `input` (when there is one) and
`form`.

## Examples

``` r
tfl_plot("risk", list(tfl_item("tfl_risk_panel", list(fit = "fit"))))
#> <tfl_item> risk()
```
