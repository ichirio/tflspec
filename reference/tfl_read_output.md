# Read and write a report's YAML file

`tfl_read_output()` reads `spec/outputs/<id>.yml`: the `!r` and `!unset`
tags become
[`tfl_r()`](https://ichirio.github.io/tflspec/reference/tfl_r.md) and
[`tfl_unset()`](https://ichirio.github.io/tflspec/reference/tfl_r.md), a
`{fn:, args:}` map a
[`tfl_call()`](https://ichirio.github.io/tflspec/reference/tfl_r.md),
and each item of `content:` (`- plan_cells: {...}`) a
[`tfl_item()`](https://ichirio.github.io/tflspec/reference/tfl_r.md)
with `from = "own"`. A file whose top is `outputs:` holds several
reports (a family written in one go): a list of them comes back, each
with the file's `base:` merged under it as a plain list (the layering
with `defaults` is not done here). `tfl_write_output()` writes one
report back in the same form.

## Usage

``` r
tfl_read_output(path)

tfl_write_output(x, path)
```

## Arguments

- path:

  The file.

- x:

  A `tfl_output`.

## Value

`tfl_read_output()`: a `tfl_output`, or a list of them.
`tfl_write_output()`: `path`, invisibly.

## Several objects in one report

One report (one RTF, one template) can hold several objects on its pages
Its content makes them, each named: object cards
(`- {name, from, calls}`: `from` the object it starts from – `ard`, the
report's `data`, an object made above or a study dataset of
`spec/data.yml` – and `calls` its items), or its own code
(`content: !r`) that leaves a named list in `content`. Its
`page: layout:` places them, by name, in order, each row with
[`rtfreporter::rtf_tables()`](https://ichirio.github.io/rtfreporter/reference/rtf_tables.html)'s
items: `object` (its name), `page_break` (not written: a new page,
`TRUE` as rtfreporter's; `false`: on under the object before),
`space_before`, `first_rows` (with `page_break: false`), `cont_title`,
`titles`, `footnotes` (the object's own, as `page: titles:` writes
them). The report's `page: titles:` go above the first object, its
`page: footnotes:` below the last. One object may keep the fixed name
`plan`; two or more are named. No `layout:`: the last object is placed
(it is `plan`). An object the layout places that the content does not
make, one placed twice, or one that is not a table (a `table_plan`, a
data frame, `rtftable` pages) stops (class `tfl_page_layout`); a table
made, not placed and not used by another object is a note of
`tfl_check_spec(build = TRUE)`. Tables and listings for now; figures in
a layout come later (a figure placed stops, class
`tfl_page_layout_phase2`). The old `contents:` key stops with the form
to write instead.
[`tfl_run_output()`](https://ichirio.github.io/tflspec/reference/tfl_run_output.md)
makes the RTF;
[`tfl_content_run()`](https://ichirio.github.io/tflspec/reference/tfl_content_run.md)
makes the objects.

    content:
      - {name: demog, from: ard, calls: [{normalize_ard: {}}, {table_plan: {cols: TRT01A}}]}
      - {name: severe, from: adae, calls: [!r 'dplyr::filter(AESEV == "SEVERE")']}
      - {name: ae_list, from: severe, calls: [{table_plan: {}}, {plan_paginate_rows: {max_rows: 20}}]}
    page:
      layout:
        - {object: demog}
        - {object: ae_list, page_break: false, space_before: 1}

## Examples

``` r
f <- system.file("extdata", "spec-yaml", "outputs", "T-14-1-1.yml", package = "tflspec")
out <- tfl_read_output(f)
out$content[[1]]
#> <tfl_item> table_plan(cols, rows)
```
