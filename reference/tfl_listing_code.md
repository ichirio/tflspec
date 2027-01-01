# The code that makes a listing from its definition

Writes the part of a listing program that reads the data, subsets,
reworks and sorts it, and lays it out:
`content <- as_rtftables(data, listing = lst)`. The program's setup
([`library(rtfreporter)`](https://github.com/ichirio/rtfreporter)) and
its report are the caller's.

## Usage

``` r
tfl_listing_code(
  spec,
  output_id = NULL,
  datasets = NULL,
  rework = NULL,
  type = "multiline",
  codelists = NULL,
  part = c("all", "data", "content"),
  ard = NULL
)
```

## Arguments

- spec:

  A
  [`tfl_listing_spec()`](https://ichirio.github.io/tflspec/reference/tfl_listing_spec.md).

- output_id:

  The listing; may be left out when the definition has one.

- datasets:

  The data catalog (see
  [`tfl_read_data_code()`](https://ichirio.github.io/tflspec/reference/tfl_read_data_code.md));
  `NULL`: `ard`'s.

- rework:

  Code run on `data` before it is sorted, or `NULL`. One expression is
  written as it is; code of several runs in a scope of its own,
  `data <- local({ ...; data })`, so only `data` comes out of it.

- type:

  The listing type when the listing's `type` is blank (one of
  rtfreporter's `listing_spec()` types).

- codelists:

  The reports' code lists (a table definition's `codelists` sheet, or a
  data frame with `output_id`, `variable`, `value`, `label`, `order`):
  the listing's rows are put on its data after its condition
  (`cl_<variable>` and `set_levels()`, see
  [`tfl_helpers_code()`](https://ichirio.github.io/tflspec/reference/tfl_helpers_code.md))
  – each column of its records that has a list (shown, sorted by, or one
  a column across or a row of a table of the records is made from) a
  factor in its list's order (it sorts so), its values as the list has
  them; a list of a column the records do not have changes nothing.
  Before them the arms are put in their numeric order by
  `order_levels()` (`TRT01A` by `TRT01AN`; a list wins), so a sort on an
  arm sorts so. The columns are factors of the codes, in the list's
  order (for sorting); a label, when the display needs one, goes in the
  listing's `rework` code, e.g.
  `SEX = unname(cl_sex[as.character(SEX)])`.

- part:

  `"all"` (the whole of it), `"data"` (the data, up to its order: what a
  report's content step of its own code reads as `data`) or `"content"`
  (the listing laid out from a `data` made before – by a report's data
  step of its own code: its code lists, its order, its columns).

- ard:

  The ARD definition
  ([`tfl_ard_spec()`](https://ichirio.github.io/tflspec/reference/tfl_ard_spec.md)),
  for a listing that reads an analysis data (`data`, a data_id of its
  report's `analysis_data`) or keeps the subjects of an analysis set
  (`population_id`): the program starts with their part of the ARD
  program
  ([`tfl_ard_code()`](https://ichirio.github.io/tflspec/reference/tfl_ard_code.md)'s
  `part = "data"`), and lists the data it makes.

## Value

The code, one element per line; `NULL` when the listing names no dataset
yet (`part = "content"`: no columns yet).

## Examples

``` r
spec <- tfl_listing_spec(
  listings = data.frame(output_id = "L-1", dataset = "ADAE",
                        sort = "USUBJID"),
  listing_cols = data.frame(output_id = "L-1",
                            vars = c("USUBJID", "AEDECOD"),
                            label = c("Subject", "Preferred term")))
catalog <- data.frame(dataset = "ADAE", path = "data/adam/adae.xpt",
                      derive = NA)
writeLines(tfl_listing_code(spec, datasets = catalog))
#> # ---- input data ----
#> adae <- haven::read_xpt("data/adam/adae.xpt")
#> adae <- blank_as_na(adae)
#> 
#> # ---- data ----
#> # its records, in its order; dates as they print
#> data <- adae |>
#>   order_levels() |>
#>   dplyr::arrange(USUBJID) |>
#>   dplyr::mutate(
#>     dplyr::across(dplyr::where(~ inherits(.x, c("Date", "POSIXt"))), format)
#>   )
#> 
#> lst <- listing_spec(
#>   list(
#>     listing_col("USUBJID", label = "Subject"),
#>     listing_col("AEDECOD", label = "Preferred term")
#>   ),
#>   type = "multiline"
#> )
#> content <- as_rtftables(data, listing = lst)
```
