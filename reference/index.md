# Package index

## ARD spec and ARD code

The analyses of a study as a workbook – its datasets, analysis sets,
analysis data and one cards / cardx call per `analyses` row – and the
short R program it stands for
([`tfl_ard_code()`](https://ichirio.github.io/tflspec/reference/tfl_ard_code.md)),
or that program run
([`tfl_build_ard()`](https://ichirio.github.io/tflspec/reference/tfl_build_ard.md)):
one study ARD.

- [`tfl_ard_spec()`](https://ichirio.github.io/tflspec/reference/tfl_ard_spec.md)
  : Make and check an ARD definition
- [`tfl_ard_spec_template()`](https://ichirio.github.io/tflspec/reference/tfl_ard_spec_template.md)
  : An empty ARD spec
- [`tfl_ard_code()`](https://ichirio.github.io/tflspec/reference/tfl_ard_code.md)
  : The R code that makes the study's ARD
- [`tfl_ard_data_names()`](https://ichirio.github.io/tflspec/reference/tfl_ard_data_names.md)
  : The data each analysis reads, by its name in the ARD program
- [`tfl_build_ard()`](https://ichirio.github.io/tflspec/reference/tfl_build_ard.md)
  : Make the study's ARD from its definition
- [`tfl_ard_for()`](https://ichirio.github.io/tflspec/reference/tfl_ard_for.md)
  : One output's part of the study ARD
- [`tfl_ard_spec_hash()`](https://ichirio.github.io/tflspec/reference/tfl_ard_spec_hash.md)
  : A fingerprint of one output's ARD definition

### Methods, statistics and functions of one’s own

What a `method` may name: the keywords, any cards / cardx function and
its arguments, an analysis written as R (`custom`), a function of the
study’s own.

- [`tfl_ard_methods()`](https://ichirio.github.io/tflspec/reference/tfl_ard_methods.md)
  : The methods an analysis row may name

- [`tfl_ard_statistics()`](https://ichirio.github.io/tflspec/reference/tfl_ard_statistics.md)
  : The statistics an ARD analysis may ask for

- [`tfl_read_ard_methods()`](https://ichirio.github.io/tflspec/reference/tfl_read_ard_methods.md)
  [`tfl_read_ard_statistics()`](https://ichirio.github.io/tflspec/reference/tfl_read_ard_methods.md)
  [`tfl_write_ard_methods()`](https://ichirio.github.io/tflspec/reference/tfl_read_ard_methods.md)
  [`tfl_write_ard_statistics()`](https://ichirio.github.io/tflspec/reference/tfl_read_ard_methods.md)
  : Read and write the ARD methods and statistics part files

- [`tfl_read_code_templates()`](https://ichirio.github.io/tflspec/reference/tfl_read_code_templates.md)
  [`tfl_write_code_templates()`](https://ichirio.github.io/tflspec/reference/tfl_read_code_templates.md)
  [`tfl_read_setup_code()`](https://ichirio.github.io/tflspec/reference/tfl_read_code_templates.md)
  [`tfl_write_setup_code()`](https://ichirio.github.io/tflspec/reference/tfl_read_code_templates.md)
  : Read and write the code templates and the setup code part files

- [`tfl_formats()`](https://ichirio.github.io/tflspec/reference/tfl_formats.md)
  : A SPEC's formats, checked once, as the ARD or plan_digits() writes
  them

- [`tfl_ard_functions()`](https://ichirio.github.io/tflspec/reference/tfl_ard_functions.md)
  : The ARD functions an analysis may call

- [`tfl_ard_args()`](https://ichirio.github.io/tflspec/reference/tfl_ard_args.md)
  : The arguments of one ARD function, and how each is filled in

- [`tfl_ard_model_args()`](https://ichirio.github.io/tflspec/reference/tfl_ard_model_args.md)
  :

  The arguments of a model cardx fits: `method.args`

- [`tfl_ard_as_custom()`](https://ichirio.github.io/tflspec/reference/tfl_ard_as_custom.md)
  : An analysis as R: the code of a custom analysis

- [`tfl_ard_function_template()`](https://ichirio.github.io/tflspec/reference/tfl_ard_function_template.md)
  : Start an ARD function of one's own from a template

## The functions the programs call

The code of the functions the generated programs call as they run (the
code lists on a data, the ids in front, the formats, the study ARD),
which a study keeps in a file of its own: its programs run without
tflspec.

- [`tfl_helpers_code()`](https://ichirio.github.io/tflspec/reference/tfl_helpers_code.md)
  : The functions a study's generated programs call
- [`tfl_study_layout()`](https://ichirio.github.io/tflspec/reference/tfl_study_layout.md)
  : The folder layout of a study

## Data, analysis data and populations

The `datasets`, `populations` and `analysis_data` sheets of the ARD spec
say what is read and how the analysis data are made (see
[`tfl_ard_spec()`](https://ichirio.github.io/tflspec/reference/tfl_ard_spec.md));
these write the line that reads a dataset and give data to try things
on.

- [`tfl_read_data_code()`](https://ichirio.github.io/tflspec/reference/tfl_read_data_code.md)
  : The code that reads one dataset of a data catalog
- [`tfl_read_adam()`](https://ichirio.github.io/tflspec/reference/tfl_read_adam.md)
  : Read ADaM datasets
- [`tfl_example_adam()`](https://ichirio.github.io/tflspec/reference/tfl_example_adam.md)
  : Example ADaM-like data for trying tflspec

### An oncology sample study

Simulated ADaM datasets of one oncology study, XYZ-ONC-01 (Drug X vs
Control), that agree with one another; its SAP and CRF outline are in
`system.file("sample", "onco", package = "tflspec")`.

- [`adsl`](https://ichirio.github.io/tflspec/reference/adsl.md) :
  Oncology sample study XYZ-ONC-01: subject level (ADSL)
- [`adex`](https://ichirio.github.io/tflspec/reference/adex.md) :
  Oncology sample study XYZ-ONC-01: exposure (ADEX)
- [`adae`](https://ichirio.github.io/tflspec/reference/adae.md) :
  Oncology sample study XYZ-ONC-01: adverse events (ADAE)
- [`adlb`](https://ichirio.github.io/tflspec/reference/adlb.md) :
  Oncology sample study XYZ-ONC-01: laboratory (ADLB)
- [`advs`](https://ichirio.github.io/tflspec/reference/advs.md) :
  Oncology sample study XYZ-ONC-01: vital signs (ADVS)
- [`adrs`](https://ichirio.github.io/tflspec/reference/adrs.md) :
  Oncology sample study XYZ-ONC-01: tumour response (ADRS)
- [`adtr`](https://ichirio.github.io/tflspec/reference/adtr.md) :
  Oncology sample study XYZ-ONC-01: tumour sizes (ADTR)
- [`adtte`](https://ichirio.github.io/tflspec/reference/adtte.md) :
  Oncology sample study XYZ-ONC-01: time to event (ADTTE)

## Document import

A study’s define (Define-XML 2.0 / 2.1, or the workbook it is made from)
read by rule: its datasets, variables and code lists, and a report’s
code lists and labels as `codelists` rows.

- [`tfl_read_define()`](https://ichirio.github.io/tflspec/reference/tfl_read_define.md)
  : Read a Define-XML (2.0 or 2.1; a 1.0 for its datasets, variables and
  code lists)

- [`tfl_read_define_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_define_spec.md)
  : Read a define spec workbook (an import profile)

- [`tfl_define_profile()`](https://ichirio.github.io/tflspec/reference/tfl_define_profile.md)
  : An import profile for a define spec workbook

- [`tfl_define_codelists()`](https://ichirio.github.io/tflspec/reference/tfl_define_codelists.md)
  :

  A define's code lists as a report's `codelists` rows

## Spec files (YAML)

A study’s spec as files: one report a file, its `content:` a list of
items, one function call each; read, layered over the study’s defaults,
checked against the schema, written as code, and converted from the
workbooks.

- [`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md)
  [`tfl_read_outputs()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md)
  : Read a study's YAML spec
- [`tfl_read_output()`](https://ichirio.github.io/tflspec/reference/tfl_read_output.md)
  [`tfl_write_output()`](https://ichirio.github.io/tflspec/reference/tfl_read_output.md)
  : Read and write a report's YAML file
- [`tfl_resolve_output()`](https://ichirio.github.io/tflspec/reference/tfl_resolve_output.md)
  : A report folded on its template's chain
- [`tfl_page_origins()`](https://ichirio.github.io/tflspec/reference/tfl_page_origins.md)
  : Where each field of a report's page comes from
- [`tfl_set_report_set()`](https://ichirio.github.io/tflspec/reference/tfl_set_report_set.md)
  : Write a report's analysis set
- [`tfl_styles()`](https://ichirio.github.io/tflspec/reference/tfl_styles.md)
  : The style definitions of a study's series
- [`tfl_run_output()`](https://ichirio.github.io/tflspec/reference/tfl_run_output.md)
  : Build a report's RTF from its YAML file
- [`tfl_output_objects()`](https://ichirio.github.io/tflspec/reference/tfl_output_objects.md)
  : A report's named objects, and where each is used
- [`tfl_default_name()`](https://ichirio.github.io/tflspec/reference/tfl_default_name.md)
  : The default name of a new object of a report
- [`tfl_write_study_part()`](https://ichirio.github.io/tflspec/reference/tfl_write_study_part.md)
  : Write one part of a study's YAML spec
- [`tfl_study_rounding()`](https://ichirio.github.io/tflspec/reference/tfl_study_rounding.md)
  : The study's rounding, on every report
- [`tfl_study_fields()`](https://ichirio.github.io/tflspec/reference/tfl_study_fields.md)
  : The fields of study.yml
- [`tfl_schema()`](https://ichirio.github.io/tflspec/reference/tfl_schema.md)
  : The spec schema: the arguments a spec item may give, and their types
- [`tfl_arg_defs()`](https://ichirio.github.io/tflspec/reference/tfl_arg_defs.md)
  : The definitions of the arguments a card takes
- [`tfl_choice_sources()`](https://ichirio.github.io/tflspec/reference/tfl_choice_sources.md)
  : The closed list of choice sources
- [`tfl_args_to_r()`](https://ichirio.github.io/tflspec/reference/tfl_args_to_r.md)
  [`tfl_args_from_r()`](https://ichirio.github.io/tflspec/reference/tfl_args_to_r.md)
  : An item's arguments as R, and R as an item's arguments
- [`tfl_schema_check()`](https://ichirio.github.io/tflspec/reference/tfl_schema_check.md)
  : Check one spec item against the schema
- [`tfl_check_spec()`](https://ichirio.github.io/tflspec/reference/tfl_check_spec.md)
  : Check a study's SPEC against the packages installed: one call
- [`tfl_check_findings()`](https://ichirio.github.io/tflspec/reference/tfl_check_findings.md)
  [`tfl_check_key()`](https://ichirio.github.io/tflspec/reference/tfl_check_findings.md)
  : A report's problems as the review's table, and the key of its result
- [`tfl_spec_r_exprs()`](https://ichirio.github.io/tflspec/reference/tfl_spec_r_exprs.md)
  : The R expressions of a SPEC
- [`tfl_study_refs()`](https://ichirio.github.io/tflspec/reference/tfl_study_refs.md)
  : The study's code lists a report refers to
- [`tfl_check_study_refs()`](https://ichirio.github.io/tflspec/reference/tfl_check_study_refs.md)
  : Check the references to the study's code lists, in memory
- [`tfl_data_code()`](https://ichirio.github.io/tflspec/reference/tfl_data_code.md)
  : The code that makes the objects a report's content reads
- [`tfl_schema_help()`](https://ichirio.github.io/tflspec/reference/tfl_schema_help.md)
  : The help of a spec item's argument
- [`tfl_content_code()`](https://ichirio.github.io/tflspec/reference/tfl_content_code.md)
  : The code of a report's content, from its spec file
- [`tfl_content_run()`](https://ichirio.github.io/tflspec/reference/tfl_content_run.md)
  : Make a report's content, from its spec file, without its code
- [`tfl_content_source()`](https://ichirio.github.io/tflspec/reference/tfl_content_source.md)
  : What a report's content reads
- [`tfl_bign_values()`](https://ichirio.github.io/tflspec/reference/tfl_bign_values.md)
  [`tfl_bign_drop()`](https://ichirio.github.io/tflspec/reference/tfl_bign_values.md)
  : BIGN: the column headings' N, apart from the table's rows
- [`tfl_convert_sheets_to_yaml()`](https://ichirio.github.io/tflspec/reference/tfl_convert_sheets_to_yaml.md)
  [`tfl_yaml_from_sheets()`](https://ichirio.github.io/tflspec/reference/tfl_convert_sheets_to_yaml.md)
  : Convert a study's definition sheets to the YAML spec
- [`tfl_write_spec_xlsx()`](https://ichirio.github.io/tflspec/reference/tfl_write_spec_xlsx.md)
  : Write the flat view of a study's YAML spec as a workbook
- [`tfl_sheets_from_yaml()`](https://ichirio.github.io/tflspec/reference/tfl_sheets_from_yaml.md)
  [`tfl_sheets_from_spec()`](https://ichirio.github.io/tflspec/reference/tfl_sheets_from_yaml.md)
  : The YAML spec as sheets

## Table spec and table plan

A table as a workbook: its roles and the rtfreporter plan verbs it
stands for, as a plan
([`tfl_table_plan()`](https://ichirio.github.io/tflspec/reference/tfl_table_plan.md))
or as code
([`tfl_table_code()`](https://ichirio.github.io/tflspec/reference/tfl_table_code.md));
a plan written in code back to a workbook.

- [`tfl_table_spec()`](https://ichirio.github.io/tflspec/reference/tfl_table_spec.md)
  : A workbook-shaped definition of how an ARD becomes a table
- [`tfl_table_plan()`](https://ichirio.github.io/tflspec/reference/tfl_table_plan.md)
  : A table's plan from its definition
- [`tfl_normalize_code()`](https://ichirio.github.io/tflspec/reference/tfl_normalize_code.md)
  : The line that normalizes a table's ARD
- [`tfl_table_code()`](https://ichirio.github.io/tflspec/reference/tfl_table_code.md)
  : The code of a table's plan, from its definition
- [`tfl_fill_widths()`](https://ichirio.github.io/tflspec/reference/tfl_fill_widths.md)
  : Write the default column widths into the reports that have none
- [`tfl_col_header_auto()`](https://ichirio.github.io/tflspec/reference/tfl_col_header_auto.md)
  : The automatic column header of a table report
- [`tfl_col_header_fit()`](https://ichirio.github.io/tflspec/reference/tfl_col_header_fit.md)
  : Fit an edited column header to a report's arguments
- [`tfl_col_header_unedited()`](https://ichirio.github.io/tflspec/reference/tfl_col_header_unedited.md)
  : Is a report's column header the automatic one?

## Template SPEC

A report’s YAML file may be a template SPEC, `template: {name, args}`,
naming a template of a series:
[`tfl_resolve_output()`](https://ichirio.github.io/tflspec/reference/tfl_resolve_output.md)
resolves it and
[`tfl_template_to_spec()`](https://ichirio.github.io/tflspec/reference/tfl_template_to_spec.md)
writes it out as its items.

- [`tfl_template_to_spec()`](https://ichirio.github.io/tflspec/reference/tfl_template_to_spec.md)
  : A template report written out as its items
- [`tfl_template_resolve()`](https://ichirio.github.io/tflspec/reference/tfl_template_resolve.md)
  : A report's template with its values filled in

## Template SPEC, series

A series is a versioned folder of template SPECs (`tflspec_v1`, …) with
its common values in `series.yml`. A study copies the series and the
templates its reports use into `spec/series/<series>/` (tflplanner’s
`tfl_copy_templates()`), reads only its copy and changes it there.

- [`tfl_series_dir()`](https://ichirio.github.io/tflspec/reference/tfl_series_dir.md)
  [`tfl_series_read()`](https://ichirio.github.io/tflspec/reference/tfl_series_dir.md)
  : Series of templates
- [`tfl_series_look_from_sheets()`](https://ichirio.github.io/tflspec/reference/tfl_series_look_from_sheets.md)
  : Write a workbook's study-wide look into a series

## Report spec, titles, footnotes, headers and tokens

The page, the running header and footer, the titles and footnotes, the
tokens: the document around a table, a listing or a figure.

- [`tfl_report()`](https://ichirio.github.io/tflspec/reference/tfl_report.md)
  : Build a report's RTF document from its definition
- [`tfl_report_code()`](https://ichirio.github.io/tflspec/reference/tfl_report_code.md)
  : The code of a report's document, from its definition
- [`tfl_report_setup_code()`](https://ichirio.github.io/tflspec/reference/tfl_report_setup_code.md)
  : The study's setup code for its report programs
- [`tfl_study_setup_code()`](https://ichirio.github.io/tflspec/reference/tfl_study_setup_code.md)
  : The lines of the study's setup file that tflspec owns
- [`tfl_report_tokens()`](https://ichirio.github.io/tflspec/reference/tfl_report_tokens.md)
  : A report's tokens
- [`tfl_report_path()`](https://ichirio.github.io/tflspec/reference/tfl_report_path.md)
  : Where a report's RTF file goes
- [`tfl_combine_rtf()`](https://ichirio.github.io/tflspec/reference/tfl_combine_rtf.md)
  : Combine a study's report RTFs into one RTF with a table of contents

## Listings

Two sheets keyed by `output_id`, the pages and the program.

- [`tfl_listing_spec()`](https://ichirio.github.io/tflspec/reference/tfl_listing_spec.md)
  : A listing definition: read, write and check it
- [`tfl_listing_code()`](https://ichirio.github.io/tflspec/reference/tfl_listing_code.md)
  : The code that makes a listing from its definition

## Figures

A figure report’s content: function calls, and the ggplot2 script it
stands for.

- [`tfl_fig_content_from_r()`](https://ichirio.github.io/tflspec/reference/tfl_fig_content_from_r.md)
  : A ggplot2 program as a figure's content
- [`tfl_fig_page_size()`](https://ichirio.github.io/tflspec/reference/tfl_fig_page_size.md)
  : A figure's size on its report's page
- [`tfl_r()`](https://ichirio.github.io/tflspec/reference/tfl_r.md)
  [`tfl_unset()`](https://ichirio.github.io/tflspec/reference/tfl_r.md)
  [`tfl_call()`](https://ichirio.github.io/tflspec/reference/tfl_r.md)
  [`tfl_item()`](https://ichirio.github.io/tflspec/reference/tfl_r.md)
  [`tfl_output()`](https://ichirio.github.io/tflspec/reference/tfl_r.md)
  : R objects of the YAML spec

### Figure content functions

The ggplot a figure template names in its `figure:` key, drawn from what
the template’s analysis makes (a model, the ARD).

- [`km_curves()`](https://ichirio.github.io/tflspec/reference/km_curves.md)
  : Kaplan-Meier curves: the figure content of f_km_fn

- [`forest_hr()`](https://ichirio.github.io/tflspec/reference/forest_hr.md)
  : Hazard ratio by subgroup: the figure content of f_forest_hr

- [`rate_plot()`](https://ichirio.github.io/tflspec/reference/rate_plot.md)
  : Rates by group beside the risk difference: the figure content of
  f_rate_plot

- [`tfl_km_summary()`](https://ichirio.github.io/tflspec/reference/tfl_km_summary.md)
  : The summary table of a KM figure, from the ARD

- [`tfl_legend_n()`](https://ichirio.github.io/tflspec/reference/tfl_legend_n.md)
  : Each group's name with its N, for a figure's legend

- [`tfl_code_labels()`](https://ichirio.github.io/tflspec/reference/tfl_code_labels.md)
  : A variable's labels in the report's code list, for a figure

- [`tfl_group_keys()`](https://ichirio.github.io/tflspec/reference/tfl_group_keys.md)
  :

  The groups a figure's `colours`, `shapes` or `linetypes` name, by
  their values

- [`tfl_scatter_points()`](https://ichirio.github.io/tflspec/reference/tfl_scatter_points.md)
  : The points of a scatter plot, a subject each

- [`tfl_check_groups()`](https://ichirio.github.io/tflspec/reference/tfl_check_groups.md)
  : Stop when the data have fewer groups than an analysis needs

- [`tfl_check_ref()`](https://ichirio.github.io/tflspec/reference/tfl_check_ref.md)
  : Stop when a reference group is not one of the data's groups

### Figure style

Every look-and-feel value of a study’s figures, in one place.

- [`tfl_fig_style()`](https://ichirio.github.io/tflspec/reference/tfl_fig_style.md)
  [`tfl_fig_style_template()`](https://ichirio.github.io/tflspec/reference/tfl_fig_style.md)
  [`tfl_read_fig_style()`](https://ichirio.github.io/tflspec/reference/tfl_fig_style.md)
  : The figure style standard
- [`tfl_fig_setup_code()`](https://ichirio.github.io/tflspec/reference/tfl_fig_setup_code.md)
  [`tfl_check_fig()`](https://ichirio.github.io/tflspec/reference/tfl_fig_setup_code.md)
  : The helper script of a study's figure programs
- [`tfl_time_unit_days()`](https://ichirio.github.io/tflspec/reference/tfl_time_unit_days.md)
  : The days in a week, a month and a year
- [`tfl_fig_palettes()`](https://ichirio.github.io/tflspec/reference/tfl_fig_palettes.md)
  : Colour palette presets

### Figure types

The catalogue of figure types.

- [`tfl_fig_types()`](https://ichirio.github.io/tflspec/reference/tfl_fig_types.md)
  : Figure types and styles
- [`tfl_fig_catalog()`](https://ichirio.github.io/tflspec/reference/tfl_fig_catalog.md)
  : Catalogue of clinical figure types

## CDISC ARS export and import

The specs as CDISC’s Analysis Results Standard (JSON, and CDISC’s Excel
template to read), run by siera; anyone’s ARS back as specs.

- [`tfl_ars()`](https://ichirio.github.io/tflspec/reference/tfl_ars.md)
  : The specs as a CDISC ARS reporting event
- [`tfl_write_ars_json()`](https://ichirio.github.io/tflspec/reference/tfl_write_ars_json.md)
  : Write a CDISC ARS reporting event as JSON
- [`tfl_write_ars_xlsx()`](https://ichirio.github.io/tflspec/reference/tfl_write_ars_xlsx.md)
  : Write a CDISC ARS reporting event as CDISC's Excel template
- [`tfl_ars_unmapped()`](https://ichirio.github.io/tflspec/reference/tfl_ars_unmapped.md)
  : What the ARS does not say
- [`tfl_ars_ard()`](https://ichirio.github.io/tflspec/reference/tfl_ars_ard.md)
  : Make the ARD of a CDISC ARS reporting event with siera
- [`tfl_read_ars_json()`](https://ichirio.github.io/tflspec/reference/tfl_read_ars_json.md)
  : Read a CDISC ARS reporting event from JSON
- [`tfl_ars_to_specs()`](https://ichirio.github.io/tflspec/reference/tfl_ars_to_specs.md)
  : A CDISC ARS reporting event as tflspec specs

## The YAML spec (one file a report)

The study’s definition as YAML – `study.yml`, `spec/data.yml`,
`spec/defaults.yml`, `spec/patterns/`, `spec/toc.yml`, one
`spec/outputs/<id>.yml` a report – its objects, the layering of a report
over its defaults, the one-time conversion of the sheets, and the flat
view as a workbook.

- [`tfl_r()`](https://ichirio.github.io/tflspec/reference/tfl_r.md)
  [`tfl_unset()`](https://ichirio.github.io/tflspec/reference/tfl_r.md)
  [`tfl_call()`](https://ichirio.github.io/tflspec/reference/tfl_r.md)
  [`tfl_item()`](https://ichirio.github.io/tflspec/reference/tfl_r.md)
  [`tfl_output()`](https://ichirio.github.io/tflspec/reference/tfl_r.md)
  : R objects of the YAML spec
- [`tfl_report_params()`](https://ichirio.github.io/tflspec/reference/tfl_report_params.md)
  : Write all of a template's arguments in a report SPEC, or only those
  it sets
- [`tfl_plot()`](https://ichirio.github.io/tflspec/reference/tfl_plot.md)
  : A plot of a figure's content: its name and its items
- [`tfl_read_output()`](https://ichirio.github.io/tflspec/reference/tfl_read_output.md)
  [`tfl_write_output()`](https://ichirio.github.io/tflspec/reference/tfl_read_output.md)
  : Read and write a report's YAML file
- [`tfl_read_study_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md)
  [`tfl_read_outputs()`](https://ichirio.github.io/tflspec/reference/tfl_read_study_spec.md)
  : Read a study's YAML spec
- [`tfl_resolve_output()`](https://ichirio.github.io/tflspec/reference/tfl_resolve_output.md)
  : A report folded on its template's chain
- [`tfl_convert_sheets_to_yaml()`](https://ichirio.github.io/tflspec/reference/tfl_convert_sheets_to_yaml.md)
  [`tfl_yaml_from_sheets()`](https://ichirio.github.io/tflspec/reference/tfl_convert_sheets_to_yaml.md)
  : Convert a study's definition sheets to the YAML spec
- [`tfl_write_spec_xlsx()`](https://ichirio.github.io/tflspec/reference/tfl_write_spec_xlsx.md)
  : Write the flat view of a study's YAML spec as a workbook

## Reading and writing workbooks, the TOC

An old table definition workbook is read; a company’s table of contents
becomes report specs, and an ARD a JSON / YAML / XPT copy.

- [`tfl_read_table_spec()`](https://ichirio.github.io/tflspec/reference/tfl_read_table_spec.md)
  : Read an ARD table definition from a workbook
- [`tfl_spec_columns()`](https://ichirio.github.io/tflspec/reference/tfl_spec_columns.md)
  : What each column of a spec workbook means
- [`tfl_read_toc()`](https://ichirio.github.io/tflspec/reference/tfl_read_toc.md)
  : Read a table of contents (TOC) as report specs
- [`tfl_write_ard()`](https://ichirio.github.io/tflspec/reference/tfl_write_ard.md)
  : Write the study ARD as JSON, YAML or XPT
- [`tfl_read_ard()`](https://ichirio.github.io/tflspec/reference/tfl_read_ard.md)
  : Read an ARD written by tfl_write_ard()

## Checks

What went wrong, said before a report is made: an ARD and what a table
reads from it, a function of one’s own, the ARS, a figure, a report’s
own code.

- [`tfl_check_ard()`](https://ichirio.github.io/tflspec/reference/tfl_check_ard.md)
  : Check an ARD before a report uses it
- [`tfl_check_code()`](https://ichirio.github.io/tflspec/reference/tfl_check_code.md)
  : Check a report's own code against the rules
- [`tfl_check_ard_function()`](https://ichirio.github.io/tflspec/reference/tfl_check_ard_function.md)
  : Try an ARD function of one's own
- [`tfl_ard_conditions()`](https://ichirio.github.io/tflspec/reference/tfl_ard_conditions.md)
  : What went wrong while an ARD was made
- [`tfl_check_ars()`](https://ichirio.github.io/tflspec/reference/tfl_check_ars.md)
  : Check a CDISC ARS reporting event

## Review of the whole definition

Every report’s problems at once, one row each: what cannot be used, what
is probably wrong and what to set by hand; with the facts of the data
and of each report’s ARD.

- [`tfl_review_spec()`](https://ichirio.github.io/tflspec/reference/tfl_review_spec.md)
  : Review a study's definition
- [`tfl_review_rules()`](https://ichirio.github.io/tflspec/reference/tfl_review_rules.md)
  : The rules of the review
- [`tfl_review_templates()`](https://ichirio.github.io/tflspec/reference/tfl_review_templates.md)
  : The sentences of the review beyond its rules

## Helpers

- [`tflspec_code_options`](https://ichirio.github.io/tflspec/reference/tflspec_code_options.md)
  : How the generated programs name folders and packages
- [`print(`*`<tfl_code>`*`)`](https://ichirio.github.io/tflspec/reference/print.tfl_code.md)
  : Code object of a figure script
