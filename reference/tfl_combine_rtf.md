# Combine a study's report RTFs into one RTF with a table of contents

`tfl_combine_rtf()` puts the RTF files of a study's reports into one RTF
file, a cover and a table of contents first when asked, with
[`rtfreporter::assemble_rtf()`](https://ichirio.github.io/rtfreporter/reference/assemble_rtf.html).
It is the SPEC's part of combining a run's reports: the caller
(tflplanner) picks the run and gives its folder of RTFs and the output
file. With no `output_file` it writes nothing and lists the reports
(what a screen shows to choose from).

## Usage

``` r
tfl_combine_rtf(
  spec,
  rtf_dir,
  set = NULL,
  output_file = NULL,
  overwrite = FALSE,
  output_ids = NULL,
  cover = NULL,
  toc = TRUE,
  toc_title = "Table of Contents",
  book_page = "Page {AUTO_PAGE} of {AUTO_TOTAL_PAGES}"
)
```

## Arguments

- spec:

  The study: its folder (the one with study.yml), or the study read with
  [`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md).

- rtf_dir:

  A folder of RTF files (a run's output folder), or a character vector
  of RTF files.

- set:

  `NULL` (default): every report. A report set's name: only the reports
  whose TOC entry lists it in `sets:`.

- output_file:

  The combined RTF file to write: a single path, in a folder that
  exists. `NULL` (default): nothing is written; the result lists the
  reports (`rows`).

- overwrite:

  `TRUE` or `FALSE`: whether an existing `output_file` may be written
  over.

- output_ids:

  `NULL` (default): the reports in the order of their numbers. A
  character vector of report ids: only those reports, in this order.

- cover:

  `NULL` (default): no cover page. A cover page:
  `list(title = , subtitle = , date = , version = )` (and `meta`, more
  lines), as
  [`rtfreporter::assemble_rtf()`](https://ichirio.github.io/rtfreporter/reference/assemble_rtf.html)'s
  `cover`; a field left out or `""` is not printed.

- toc:

  `TRUE` (default) or `FALSE`: whether a table of contents is written.

- toc_title:

  The table of contents' title, a single string, as
  [`rtfreporter::assemble_rtf()`](https://ichirio.github.io/rtfreporter/reference/assemble_rtf.html)'s
  `toc_title`.

- book_page:

  The combined file's page number, put into every `{BOOK_PAGE}` slot the
  reports' pages reserved, as
  [`rtfreporter::assemble_rtf()`](https://ichirio.github.io/rtfreporter/reference/assemble_rtf.html)'s
  `book_page`: a single string. Default
  `"Page {AUTO_PAGE} of {AUTO_TOTAL_PAGES}"` (rtfreporter's form for it:
  the page counted from the combined file's first page, of all its
  pages, a cover and the table of contents included). `NULL` turns it
  off: the slots stay empty. A report whose pages reserve no
  `{BOOK_PAGE}` slot is the same either way: there is nowhere to put the
  number (when no file has a slot, `book_page` is not passed on).

## Value

Invisibly, a list:

- `file`: the path of the file written (`output_file`); `NULL` when
  nothing is written.

- `rows`: a data frame of every report of the study, in the order of
  their numbers (not cut by `set` or `output_ids`): `output_id`,
  `number`, `title` (as printed), `toc` (the TOC line), `rtf` (its file
  in `rtf_dir`, `NA` when there is none) and `in_set` (`TRUE` when `set`
  is `NULL` or the report is in it).

- `included`: a data frame of the reports in the file, in order
  (`output_id`, `number`, `title`, `toc`, `rtf`); `NULL` when nothing is
  written.

- `missing`: a data frame of the reports left out for want of an RTF
  (`output_id`, `number`, `title`), no rows when none is; `NULL` when
  nothing is written.

## Details

- **The reports and their order:** the study's reports in the order of
  their numbers (`"Table 14.1.1"`, below), the numbers' digits read as
  numbers: `"Table 14.1.2"` before `"Table 14.1.10"`, otherwise in plain
  string order (`"Figure"` before `"Listing"` before `"Table"`); a
  report with no number by its id. With `set`, only the reports whose
  TOC entry names that report set (`sets:`). With `output_ids`, only
  those reports, in that order; with `set` too, those of `output_ids`
  that are in the set, in `output_ids`' order. An id that is not a
  report of the study is an error that names it.

- **Each report's RTF:** the file whose name is the one the report's
  program writes
  ([`tfl_report_path()`](https://ichirio.github.io/tflspec/reference/tfl_report_path.md)'s
  file name), in `rtf_dir`.

- **The TOC lines:** the report's number (`"Table 14.1.1"`, its
  `{OUTPUT_LABEL}`), a space and its title as printed: the lines of the
  page's header or titles that print the report's own tokens
  (`{OUTPUT_TITLE}`, `{OUTPUT_POPULATION}`; the series' header prints
  them), their tokens filled, then the page's own `titles` lines; the
  lines joined with a space. The lines are those the check of the
  printed titles reads (tflplanner's K05); a line that is the number
  itself, or whose token the report leaves empty, is left out. With
  `toc = FALSE` no table of contents is written. The table of contents
  lists the reports in the file's order.

- **A report with no RTF:** without `output_ids`, it is left out of the
  file; it is in the result's `missing`, and one message lists them all.
  A report named in `output_ids` with no RTF is an error that names it.
  When no report has an RTF, it stops.

- **One RTF:**
  [`rtfreporter::assemble_rtf()`](https://ichirio.github.io/rtfreporter/reference/assemble_rtf.html)
  combines two files or more. When only one report is combined, its file
  is copied to `output_file` as it is, with a message: no cover, table
  of contents or book page number is added to it.

The study's reports are read once, and their titles read from each
report's page and tokens without resolving its content (a report whose
page depends on its template's arguments is resolved, once): the work
grows with the number of reports, never its square.

## See also

[`tfl_report_path()`](https://ichirio.github.io/tflspec/reference/tfl_report_path.md),
[`rtfreporter::assemble_rtf()`](https://ichirio.github.io/rtfreporter/reference/assemble_rtf.html)

## Examples

``` r
# a fictional study of three reports; the RTFs of two of them
d <- file.path(tempfile(), "study")
dir.create(file.path(d, "spec", "outputs"), recursive = TRUE)
writeLines(c("spec_version: 3", "study_id: STUDY-X",
             "settings: {file: '{output_id}.rtf'}"), file.path(d, "study.yml"))
writeLines(c("outputs:",
             "  - {id: T-14-1-1, kind: table, sets: [Topline]}",
             "  - {id: T-14-2-1, kind: table}",
             "  - {id: T-14-3-1, kind: table, sets: [Topline]}"),
           file.path(d, "spec", "toc.yml"))
# its copy of the series' page (the header prints each report's label)
ser <- file.path(d, "spec", "series", "tflspec_v1")
dir.create(file.path(ser, "templates"), recursive = TRUE)
invisible(file.copy(file.path(tfl_series_dir("tflspec_v1"), "series.yml"), ser))
invisible(file.copy(file.path(tfl_series_dir("tflspec_v1"), "templates", "page_standard.yml"),
                    file.path(ser, "templates")))
titles <- c("T-14-1-1" = "Demographics", "T-14-2-1" = "Disposition",
            "T-14-3-1" = "Adverse Events")
for (id in names(titles)) {
  writeLines(c(paste0("id: ", id), "kind: table", paste0("label: ", titles[[id]]),
               "template: {name: tflspec_v1/page_standard}",
               "tokens: {OUTPUT_POPULATION: Safety Population}"),
             file.path(d, "spec", "outputs", paste0(id, ".yml")))
}
rtf <- file.path(tempdir(), "run-output")
dir.create(rtf, showWarnings = FALSE)
for (id in c("T-14-1-1", "T-14-3-1")) {
  doc <- rtfreporter::rtf_document() |>
    rtfreporter::rtf_tables(data.frame(Parameter = "Age", Value = "51.0")) |>
    rtfreporter::rtf_titles(list(c(id, titles[[id]])))
  rtfreporter::generate_rtfreport(doc, file.path(rtf, paste0(id, ".rtf")),
                                  overwrite = TRUE)
}
# the reports to choose from (nothing written)
tfl_combine_rtf(d, rtf)$rows[c("output_id", "toc", "rtf")]
#>   output_id                                             toc
#> 1  T-14-1-1   Table 14.1.1 Demographics (Safety Population)
#> 2  T-14-2-1    Table 14.2.1 Disposition (Safety Population)
#> 3  T-14-3-1 Table 14.3.1 Adverse Events (Safety Population)
#>                                       rtf
#> 1 /tmp/RtmpPsVYmL/run-output/T-14-1-1.rtf
#> 2                                    <NA>
#> 3 /tmp/RtmpPsVYmL/run-output/T-14-3-1.rtf
out <- tempfile(fileext = ".rtf")
res <- tfl_combine_rtf(d, rtf, output_file = out)
#> tfl_combine_rtf(): 1 report(s) with no RTF left out: T-14-2-1.
res$included[c("output_id", "toc")]
#>   output_id                                             toc
#> 1  T-14-1-1   Table 14.1.1 Demographics (Safety Population)
#> 2  T-14-3-1 Table 14.3.1 Adverse Events (Safety Population)
res$missing
#>   output_id       number                           title
#> 1  T-14-2-1 Table 14.2.1 Disposition (Safety Population)
# one report set only
res <- tfl_combine_rtf(d, rtf, set = "Topline", output_file = out, overwrite = TRUE)
res$included$output_id
#> [1] "T-14-1-1" "T-14-3-1"
# the reports chosen, in the order chosen, with a cover and no TOC
res <- tfl_combine_rtf(d, rtf, output_file = out, overwrite = TRUE,
                       output_ids = c("T-14-3-1", "T-14-1-1"),
                       cover = list(title = "Study STUDY-X", subtitle = "Topline Results",
                                    date = "2027-01-08", version = "Draft 1"),
                       toc = FALSE)
res$included$output_id
#> [1] "T-14-3-1" "T-14-1-1"
unlink(c(dirname(d), rtf, out), recursive = TRUE)
```
