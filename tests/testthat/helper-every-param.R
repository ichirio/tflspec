# A report of every template of the package's series, for the tests that walk
# them all (test-every-param-yaml-1.R to -3.R, test-report-params.R)

# each template's report: what a report of it needs (its required args, by
# step, and its own data rows); the other params at their defaults
# (the purpose templates left tflspec_v1, canon 2026-11-24: not shipped, not
# walked here)
ep_reports <- list(
  # (a report template: t_summary with other defaults; its analysis
  # variables are the report's)
  t_dm_baseline = c("kind: table", "template:", "  name: tflspec_v1/t_dm_baseline",
                     "  continuous: [AGE]", "  categorical: [SEX]"),
  t_ae_sev_soc_pt = c("kind: table", "template:", "  name: tflspec_v1/t_ae_sev_soc_pt"),
  t_disposition = c("kind: table", "template:", "  name: tflspec_v1/t_disposition", "  population: SAF"),
  # (the third tier: a layout's defaults for one kind of report; the lab
  # report's tests stay the report's)
  t_ae_overview = c("kind: table", "template:", "  name: tflspec_v1/t_ae_overview"),
  t_ae_soc_pt = c("kind: table", "template:", "  name: tflspec_v1/t_ae_soc_pt"),
  t_ae_ser_soc_pt = c("kind: table", "template:", "  name: tflspec_v1/t_ae_ser_soc_pt"),
  t_lab_by_visit = c("kind: table", "template:", "  name: tflspec_v1/t_lab_by_visit", "  param: [ALT]"),
  t_ae_related_soc_pt = c("kind: table", "template:", "  name: tflspec_v1/t_ae_related_soc_pt"),
  t_ae_disc_soc_pt = c("kind: table", "template:", "  name: tflspec_v1/t_ae_disc_soc_pt"),
  t_vs_by_visit = c("kind: table", "template:", "  name: tflspec_v1/t_vs_by_visit", "  param: [DIABP]"),
  t_lab_shift = c("kind: table", "template:", "  name: tflspec_v1/t_lab_shift", "  param: [ALT]", "  where: AVISIT == \"WORST POST-BASELINE\""),
  t_lab_shift_grade = c("kind: table", "template:", "  name: tflspec_v1/t_lab_shift_grade", "  param: [ALT]", "  direction: high"),
  f_forest_hr = c("kind: figure", "template:", "  name: tflspec_v1/f_forest_hr", "  ref_group: Drug X",
                "  param: OS", "  subgroup_vars: [SEX]",
                "  by: TRT01A",
                "  conditions:", "    - {subgroup: SEX, subgroup_lvl: F, where: !r SEX == \"F\"}"),
  f_km = c("kind: figure", "template:", "  name: tflspec_v1/f_km",
               "  population: ITT", "  param: OS", "  by: TRT01A"),
  f_km_fn = c("kind: figure", "template:", "  name: tflspec_v1/f_km_fn",
                "  population: ITT", "  param: OS", "  by: TRT01A"),
  # (the samples of series functions, tflspec_v1/R: their reports as
  # test-sample-fns.R and inst/examples/dm-three-forms write them)
  sample_dm_fn = c("kind: table", "template:", "  name: tflspec_v1/sample_dm_fn",
                   "  by: [TRT01A]"),
  sample_dm_rows = c("kind: table", "template:", "  name: tflspec_v1/sample_dm_rows",
                     "  by: [TRT01A]"),
  sample_km_fn = c("kind: figure", "template:", "  name: tflspec_v1/sample_km_fn",
                   "  by: [TRT01A]", "  population: ITT"),
  sample_km_hybrid = c("kind: figure", "template:", "  name: tflspec_v1/sample_km_hybrid",
                       "  by: [TRT01A]", "  population: ITT"),
  sample_shift_fn = c("kind: table", "template:", "  name: tflspec_v1/sample_shift_fn",
                      "  by: [TRT01A]", "  conditions:",
                      "    - {analysis_id: SH_ALT, param: ALT}", "    - {analysis_id: SH_HGB, param: HGB}",
                      "  where: !r PARAMCD %in% c(\"ALT\", \"HGB\") & !ABLFL %in% \"Y\""),
  t_event = c("kind: table", "template:", "  name: tflspec_v1/t_event",
                    "  from: ADAE", "  by: [TRT01A]", "  events:",
                    "    - {id: ANY, label: Any TEAE}",
                    "    - {id: SER, label: Any serious TEAE, where: !r AESER == \"Y\"}"),
  t_response = c("kind: table", "template:", "  name: tflspec_v1/t_response",
                 "  population: ITT", "  param: BOR", "  by: TRT01A"),
  t_survival = c("kind: table", "template:", "  name: tflspec_v1/t_survival",
                 "  population: ITT", "  param: PFS", "  by: TRT01A"),
  t_hierarchy = c("kind: table", "template:", "  name: tflspec_v1/t_hierarchy",
                        "  from: ADAE",
                        "  by: [TRT01A]", "  hierarchy: [AEBODSYS, AEDECOD]"),
  l_records = c("kind: listing", "template:", "  name: tflspec_v1/l_records",
                      "  from: ADAE",
                      "  columns:", "    - {vars: [USUBJID], label: Subject}",
                      "    - {vars: [AEDECOD], label: Preferred term}"),
  t_pk_conc = c("kind: table", "template:", "  name: tflspec_v1/t_pk_conc",
                "  population: SAF", "  from: ADLB", "  by: [TRT01A]", "  across: AVISIT"),
  t_listing_summary = c("kind: table", "template:", "  name: tflspec_v1/t_listing_summary",
                              "  population: SAF", "  from: ADLB", "  by: [TRT01A]", "  across: PARAMCD",
                              "  where: !r AVISIT == \"BASELINE\""),
  t_shift = c("kind: table", "template:", "  name: tflspec_v1/t_shift",
                    "  by: [TRT01A]"),
  t_by_visit = c("kind: table", "template:", "  name: tflspec_v1/t_by_visit",
                       "  population: SAF", "  from: ADLB", "  param: [ALT]", "  by: [TRT01A]"),
  f_trend = c("kind: figure", "template:", "  name: tflspec_v1/f_trend",
                    "  population: SAF", "  from: ADLB", "  param: ALT", "  by: TRT01A", "  value: CHG"),
  f_box = c("kind: figure", "template:", "  name: tflspec_v1/f_box",
                  "  population: SAF", "  from: ADLB", "  param: ALT", "  by: TRT01A", "  value: AVAL"),
  f_rate_plot = c("kind: figure", "template:", "  name: tflspec_v1/f_rate_plot",
                  "  population: SAF", "  from: ADAE", "  by: TRT01A", "  row_var: AEDECOD",
                  "  ref_group: Control"),
  f_scatter_ref = c("kind: figure", "template:", "  name: tflspec_v1/f_scatter_ref",
                    "  from: ADLB", "  by: TRT01A", "  x: BASE", "  y: AVAL"),
  t_summary = c("kind: table", "template:", "  name: tflspec_v1/t_summary",
                      "  population: SAF", "  by: [TRT01A]", "  continuous: [AGE]", "  categorical: [SEX]")
)

# The report with the second data row a denominator or a header N's data names
# (adsl_all): added when an argument names it, not before (a row nothing reads
# is a warning, SR1393)
ep_with_rows <- function(o, always = FALSE) {
  if (!always && !any(grepl("adsl_all", unlist(o$template$args), fixed = TRUE))) return(o)
  ids <- vapply(o$ard$analysis_data, function(r) as.character(r$id), "")
  if (!"adsl_all" %in% ids) o$ard$analysis_data <- c(o$ard$analysis_data, list(list(id = "adsl_all", from = "ADSL")))
  o
}

# the study with every template's report in it (its id X-<template>)
ep_study <- function(root) {
  d <- as_study(root)
  unlink(list.files(file.path(d, "spec", "outputs"), full.names = TRUE))
  for (nm in names(ep_reports)) {
    txt <- ep_reports[[nm]]
    writeLines(c(paste0("id: X-", nm), paste0("label: ", nm), txt),
               file.path(d, "spec", "outputs", paste0("X-", nm, ".yml")))
  }
  invisible(suppressMessages(copy_series_templates(d, paste0("tflspec_v1/", names(ep_reports)))))
  # (the study's efficacy set: its data has ITT, no FAS)
  invisible(suppressMessages(set_series_values(d, "tflspec_v1", list(population_efficacy = "ITT"))))
  d
}
