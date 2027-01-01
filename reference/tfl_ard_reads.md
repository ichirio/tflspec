# The ARD each report of a study reads

Works out, from the study's SPEC, whose ARD each report reads, so that a
run builds those ARD before the report:

- a report with analyses of its own (its `analysis: analyses:`, or a
  template's) reads its own ARD;

- a figure whose ARD source (`page: report: ard_source:`) is `own` or
  `table:<id>` reads that report's ARD; one with no source but a
  template (`template: {name: ...}`) or a content function's card and
  analyses of its own reads its own ARD; `import:<file>` reads an ARD
  taken in, no report's.

## Usage

``` r
tfl_ard_reads(study, outputs = NULL)
```

## Arguments

- study:

  A study folder, or a `tfl_study_spec`
  ([`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md)).

- outputs:

  The reports, a named list of `tfl_output` (by id): what is on screen
  and not yet saved. The caller passes every report of the study: a
  report that is not in the list is not looked at, and a source that
  names it is "source report not found". `NULL` (default) reads the
  study's report files
  ([`tfl_read_outputs()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md));
  a file that cannot be read is a row with its reason.

## Value

A data frame, one row per read: `report` (the output id), `reads` (the
id whose ARD it reads; `NA` when that cannot be worked out), `kind`
(`"own"` or `"source"`, a figure's ARD source) and `reason` (`NA` when
worked out; otherwise `"no source"` – the design reads an ARD and no
source is chosen –, `"source not understood: <value>"` – the source is
none of `own`, `table:<id>` and `import:<file>` –,
`"source not in analyses"`, `"source report not found"`,
`"source lookup failed"` – the source report's analyses could not be
worked out –, `"ref analysis: <ref>"` – an analysis that refers to
another report's analysis (`ref`), not yet worked out –,
`"file not read: <message>"` or `"lookup failed: <message>"`). A report
that reads none has no row.

## Details

A read that cannot be worked out is a row with `reads = NA` and a
reason; a run must not start on it. What a report's own R code reads of
another report's ARD is not found here: that read stops the run when it
happens. A report file that cannot be read is named by its file's name
(`T-14-1-1.yml`: `T-14-1-1`).

## Examples

``` r
d <- system.file("extdata", "spec-yaml", package = "tflspec")
tfl_ard_reads(d)
#>     report    reads kind reason
#> 1 T-14-1-1 T-14-1-1  own   <NA>
```
