# A study's report program

The text of one report's program (`programs/tfl/<program>.R`), from
values alone: the report's values, the values its study shares between
its reports, the company's inputs, the folder layout and the date.
Nothing is read from a file, an option or a home, and nothing is
written. A program sources the study's setup, `study_setup.R`
([`tfl_setup_program()`](https://ichirio.github.io/tflspec/reference/tfl_setup_program.md)),
makes its data (the study's ARD rows, its records, its listing's data,
its figure's cards or the report's own code), then lays the report out
as its definition says
([`tfl_content_code()`](https://ichirio.github.io/tflspec/reference/tfl_content_code.md),
[`tfl_table_code()`](https://ichirio.github.io/tflspec/reference/tfl_table_code.md),
[`tfl_report_code()`](https://ichirio.github.io/tflspec/reference/tfl_report_code.md))
and writes the RTF.

## Usage

``` r
tfl_report_program(
  report,
  study = NULL,
  shared = list(),
  standards = list(),
  attached = character(),
  study_code = TRUE,
  series_dir = NULL,
  layout = tfl_study_layout(),
  date = Sys.Date(),
  generator = NULL,
  part = c("program", "data"),
  todo = TRUE,
  tokens = NULL
)
```

## Arguments

- report:

  The report's values (above).

- study:

  The study's spec
  ([`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md))
  the report's `output` is read with, or `NULL`.

- shared:

  The study's values shared by its reports (above).

- standards:

  The company's inputs: a list with any of `code_templates` (`name`,
  `code`: `table_data`, `table_process`, `figure_plot`; a template it
  does not give is none), `ard_statistics`, `ard_methods` (each a data
  frame or the path of its part file,
  [`tfl_read_code_templates()`](https://ichirio.github.io/tflspec/reference/tfl_read_code_templates.md),
  [`tfl_read_ard_methods()`](https://ichirio.github.io/tflspec/reference/tfl_read_ard_methods.md))
  and `settings` (`key`, `value`: `listing_type`). One left out is
  tflspec's own
  ([`tfl_builtin_standards()`](https://ichirio.github.io/tflspec/reference/tfl_builtin_standards.md),
  [`tfl_ard_statistics()`](https://ichirio.github.io/tflspec/reference/tfl_ard_statistics.md),
  [`tfl_ard_methods()`](https://ichirio.github.io/tflspec/reference/tfl_ard_methods.md),
  `"multiline"`).

- attached, study_code:

  The study's code context, as
  [`tfl_setup_program()`](https://ichirio.github.io/tflspec/reference/tfl_setup_program.md)
  takes it.

- series_dir:

  The folders the template series are looked for in (before tflspec's
  own).

- layout:

  The study's folders
  ([`tfl_study_layout()`](https://ichirio.github.io/tflspec/reference/tfl_study_layout.md)).
  A report's RTF goes to the folder its `settings: output_path` names;
  the layout's `tfl` folder is the one only when the study names none
  (the setting wins over the layout). The ARD files of the reports go to
  the layout's `ard` folder.

- date:

  The date the banner says.

- generator:

  What made the program, as its banner's `Generated` line says it.
  `NULL`: `"tflspec"` and its version.

- part:

  `"program"`: the whole program; `"data"`: its data part only (what
  makes the data and the content; the study's setup is
  `study_setup.R`'s, which a preview sources first), as a preview runs
  it.

- todo:

  `part = "data"`: `FALSE` gives `NULL` instead of a TODO that stops
  when nothing makes the data.

- tokens:

  Token values for the report, a named list of text
  (`list(OUTPUT_SECTION = "14.1")`), at the same layer as the report's
  own `tokens:` (as
  [`tfl_report_code()`](https://ichirio.github.io/tflspec/reference/tfl_report_code.md)
  takes them): `report$output` is a YAML report
  ([`tfl_output()`](https://ichirio.github.io/tflspec/reference/tfl_r.md));
  a name it says in its `tokens:` too stops.

## Value

The program, one element per line (an element may hold more than one
line).

## Details

`report` is a list of the report's values:

- `id`, `type` (`"table"`, `"listing"` or `"figure"`), `program` (the
  program's file name), `file` (the RTF, as the banner names it);

- `description`, `titles` (the banner's);

- `steps`: `list(data = , content = )`, a step's own code or `NA`;
  `datasets`: the datasets a step of its own code reads; `process`: a
  table's Rework (or a listing's), or `NA`;

- `ard_import`: the file of an ARD taken in, or `NULL`; `ard_object`:
  the name its program gives its ARD (`"ard"`);

- `output`: the report as its SPEC file says it, its page's text and
  tokens as the program writes them, or `NULL` (no SPEC: the study's
  sheets); `spec_output`: the report in the study's spec as it is;
  `template_listing`: a listing made from a template;

- `listing`: `NULL`, or `list(own = )` when the listing sheets define it
  (`own`: it starts from its analysis data or analysis set);

- a figure's: `design` (`NULL`, or `list(figure = TRUE)` for a figure; a
  figure designer's design is an old form and stops), `ard_source`
  (`list(kind = , id = , file = , step = )`: none, own, table or
  import), `adata` (`list(ids = , reads = )`: its analysis data and the
  datasets they read), `fig_codelists` and `size` (its size on the page:
  `width_in`, `height_in`, `mode`).

`shared` is a list of the study's values shared by its reports:
`report_setup` (whether the page section of `study_setup.R` says the
study's tokens, header and footer), `ard` (the ARD definition's tables,
a `tfl_ard_spec`), `ard_spec` (the checked
[`tfl_ard_spec()`](https://ichirio.github.io/tflspec/reference/tfl_ard_spec.md)),
`codelists`, `listings` (the
[`tfl_listing_spec()`](https://ichirio.github.io/tflspec/reference/tfl_listing_spec.md)
of the listing sheets), `sheets` and `table_sheets` (the study's spec of
its table and report sheets, and of its table sheets). A value may be
given as a function of no arguments: it is called only when the program
needs it.

## See also

[`tfl_ard_program()`](https://ichirio.github.io/tflspec/reference/tfl_ard_program.md),
[`tfl_setup_program()`](https://ichirio.github.io/tflspec/reference/tfl_setup_program.md),
[`tfl_study_program_files()`](https://ichirio.github.io/tflspec/reference/tfl_study_program_files.md)

## Examples

``` r
# a table whose data and content parts are its own code; it has no
# definition yet, so its report part is a stop() line saying so
r <- list(id = "T-1", type = "table", program = "T-1.R", file = "T-1.rtf",
          steps = list(data = "adsl <- readRDS(\"data/adam/adsl.rds\")",
                       content = "plan <- tflspec::table_plan(adsl)"),
          process = NA, ard_object = "ard")
code <- tfl_report_program(r)
code[19:31]
#>  [1] ""                                                                                                                                                
#>  [2] "data <- normalize_ard(ard)"                                                                                                                      
#>  [3] ""                                                                                                                                                
#>  [4] "data <- report_data(data, \"data\")"                                                                                                             
#>  [5] ""                                                                                                                                                
#>  [6] "# ---- content: your code ----------------------------------------------------"                                                                  
#>  [7] "# your code: leaves `content`"                                                                                                                   
#>  [8] "plan <- tflspec::table_plan(adsl)"                                                                                                               
#>  [9] ""                                                                                                                                                
#> [10] "content <- report_content(content)"                                                                                                              
#> [11] ""                                                                                                                                                
#> [12] "# ---- report ----------------------------------------------------------------"                                                                  
#> [13] "stop(\"tflplanner: the definition of T-1 does not hold: tfl_report_code(): `spec` must be a table / report spec (tfl_table_spec()); got NULL.\")"
```
