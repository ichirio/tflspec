# A subject under several treatments, one after the other (a crossover: `subject_from` a
# data set with a row for each treatment, `subjects_by: [USUBJID, TRTA]`), in the templates
# of the series.  The study and its counts by hand stand in helper-crossover.R.  Every
# report is made twice, the second time with the records in the other order.

XO_TOTAL <- "  total: true"
XO_WEEK1 <- "  where: !r AVISIT == \"Week 1\""
XO_WORST <- c("  worst_var: AESEV", "  worst_levels: [MILD, MODERATE, SEVERE]")
XO_DM <- c("  dm_rows:", "    - {variable: SEX, type: categorical}")
XO_SHIFT <- c("  conditions:", "    - {analysis_id: SH_ALT, param: ALT}")
XO_EVENTS <- c("  events:", "    - {id: ANY, label: Any event}", "    - {id: SER, label: Serious, where: !r AESER == \"Y\"}",
               "    - {id: HEA, label: Headache, where: !r AEDECOD == \"Headache\"}",
               "    - {id: FEM, label: Women, where: !r SEX == \"F\", data: adsl_sub}")
xo_h2 <- c("Drug A (N=5)", "Drug B (N=4)")
xo_h3 <- c(xo_h2, "Total (N=5)")

# A risk difference of two treatments a subject has both of
XO_RD <- "The risk difference compares the groups of TRTA as different subjects, and 4 subjects stand in more than one of them"

# One report: its template and arguments, the cells of its rows by their label (Drug A, Drug B,
# the Total), the headings, or the words it stops with; `row`, the data row its records are (NA: the subjects)
xo_case <- function(template, args, ..., head = NULL, row = "rec_sub", stop = NULL) {
  list(template = template, args = args, cells = list(...), head = head, row = row, stop = stop)
}
xo_cases <- list(
  "t_event" = xo_case("t_event", c("  from: ADAE", XO_EVENTS), "Any event" = c("3 (60.0)", "3 (75.0)"),
    Serious = c("2 (40.0)", "0"), Headache = c("1 (20.0)", "2 (50.0)"), Women = c("3 (60.0)", "2 (50.0)"),
    head = xo_h2),
  "t_event total" = xo_case("t_event", c("  from: ADAE", XO_TOTAL, XO_EVENTS),
    "Any event" = c("3 (60.0)", "3 (75.0)", "4 (80.0)"), Serious = c("2 (40.0)", "0", "2 (40.0)"),
    Headache = c("1 (20.0)", "2 (50.0)", "2 (40.0)"), Women = c("3 (60.0)", "2 (50.0)", "3 (60.0)"), head = xo_h3),
  "t_event count" = xo_case("t_event", c("  from: ADAE", "  event_count: true", XO_EVENTS[-5]),
    "Any event" = c("3 (60.0)", "4", "3 (75.0)", "5"), Serious = c("2 (40.0)", "2", "0", "0"),
    Headache = c("1 (20.0)", "2", "2 (50.0)", "2"), head = xo_h2),
  "t_event count total" = xo_case("t_event", c("  from: ADAE", "  event_count: true", XO_TOTAL, XO_EVENTS[-5]),
    "Any event" = c("3 (60.0)", "4", "3 (75.0)", "5", "4 (80.0)", "9"),
    Serious = c("2 (40.0)", "2", "0", "0", "2 (40.0)", "2"),
    Headache = c("1 (20.0)", "2", "2 (50.0)", "2", "2 (40.0)", "4"), head = xo_h3),
  "t_event diff" = xo_case("t_event", c("  from: ADAE", "  ref_group: Drug A", XO_EVENTS[-5]), stop = XO_RD),
  "t_event diff total" = xo_case("t_event", c("  from: ADAE", "  ref_group: Drug A", XO_TOTAL, XO_EVENTS[-5]), stop = XO_RD),
  "t_hierarchy" = xo_case("t_hierarchy", c("  hierarchy: [AEBODSYS, AEDECOD]"),
    "Subjects with at least one event" = c("3 (60.0)", "3 (75.0)"), GASTRO = c("2 (40.0)", "2 (50.0)"),
    Nausea = c("2 (40.0)", "1 (25.0)"), Vomiting = c("0", "1 (25.0)"), NERVOUS = c("1 (20.0)", "2 (50.0)"),
    Headache = c("1 (20.0)", "2 (50.0)"), head = xo_h2),
  "t_hierarchy total" = xo_case("t_hierarchy", c("  hierarchy: [AEBODSYS, AEDECOD]", XO_TOTAL),
    "Subjects with at least one event" = c("3 (60.0)", "3 (75.0)", "4 (80.0)"),
    GASTRO = c("2 (40.0)", "2 (50.0)", "4 (80.0)"), Nausea = c("2 (40.0)", "1 (25.0)", "3 (60.0)"),
    Vomiting = c("0", "1 (25.0)", "1 (20.0)"), NERVOUS = c("1 (20.0)", "2 (50.0)", "2 (40.0)"),
    Headache = c("1 (20.0)", "2 (50.0)", "2 (40.0)"), head = xo_h3),
  "t_hierarchy count total" = xo_case("t_hierarchy",
    c("  hierarchy: [AEBODSYS, AEDECOD]", "  event_count: true", XO_TOTAL),
    "Subjects with at least one event" = c("3 (60.0)", "4", "3 (75.0)", "5", "4 (80.0)", "9"),
    GASTRO = c("2 (40.0)", "2", "2 (50.0)", "3", "4 (80.0)", "5"),
    Nausea = c("2 (40.0)", "2", "1 (25.0)", "2", "3 (60.0)", "4"),
    Headache = c("1 (20.0)", "2", "2 (50.0)", "2", "2 (40.0)", "4"), head = xo_h3),
  "t_hierarchy diff total" = xo_case("t_hierarchy",
    c("  hierarchy: [AEBODSYS, AEDECOD]", "  ref_group: Drug A", XO_TOTAL), stop = XO_RD),
  "t_hierarchy min_diff" = xo_case("t_hierarchy",
    c("  hierarchy: [AEBODSYS, AEDECOD]", "  ref_group: Drug A", "  min_diff: 10"), stop = XO_RD),
  "t_hierarchy sort_by risk_diff" = xo_case("t_hierarchy",
    c("  hierarchy: [AEDECOD]", "  ref_group: Drug A", "  sort_by: risk_diff"), stop = XO_RD),
  "t_hierarchy min_pct total" = xo_case("t_hierarchy",
    c("  hierarchy: [AEBODSYS, AEDECOD]", "  min_pct: 50", "  min_pct_in: total", XO_TOTAL),
    Nausea = c("2 (40.0)", "1 (25.0)", "3 (60.0)"), GASTRO = c("2 (40.0)", "2 (50.0)", "4 (80.0)"),
    Headache = character(), Vomiting = character(), head = xo_h3),
  "t_hierarchy one level count total" = xo_case("t_hierarchy",
    c("  hierarchy: [AEDECOD]", "  event_count: true", XO_TOTAL),
    "Subjects with at least one event" = c("3 (60.0)", "4", "3 (75.0)", "5", "4 (80.0)", "9"),
    Nausea = c("2 (40.0)", "2", "1 (25.0)", "2", "3 (60.0)", "4"),
    Headache = c("1 (20.0)", "2", "2 (50.0)", "2", "2 (40.0)", "4"), head = xo_h3),
  "t_hierarchy one level worst total" = xo_case("t_hierarchy", c("  hierarchy: [AEDECOD]", XO_WORST, XO_TOTAL),
    "Subjects with at least one event" = c("1 (20.0)", "1 (20.0)", "1 (20.0)", "1 (25.0)", "1 (25.0)", "1 (25.0)",
      "1 (20.0)", "1 (20.0)", "2 (40.0)"),
    Headache = c("0", "0", "1 (20.0)", "1 (25.0)", "1 (25.0)", "0", "1 (20.0)", "0", "1 (20.0)"),
    Nausea = c("1 (20.0)", "1 (20.0)", "0", "0", "0", "1 (25.0)", "1 (20.0)", "1 (20.0)", "1 (20.0)")),
  "t_hierarchy worst" = xo_case("t_hierarchy", c("  hierarchy: [AEBODSYS, AEDECOD]", XO_WORST),
    "Subjects with at least one event" = c("1 (20.0)", "1 (20.0)", "1 (20.0)", "1 (25.0)", "1 (25.0)", "1 (25.0)"),
    GASTRO = c("1 (20.0)", "1 (20.0)", "0", "1 (25.0)", "0", "1 (25.0)"),
    Headache = c("0", "0", "1 (20.0)", "1 (25.0)", "1 (25.0)", "0")),
  "t_hierarchy worst total" = xo_case("t_hierarchy", c("  hierarchy: [AEBODSYS, AEDECOD]", XO_WORST, XO_TOTAL),
    "Subjects with at least one event" = c("1 (20.0)", "1 (20.0)", "1 (20.0)", "1 (25.0)", "1 (25.0)", "1 (25.0)",
      "1 (20.0)", "1 (20.0)", "2 (40.0)"),
    GASTRO = c("1 (20.0)", "1 (20.0)", "0", "1 (25.0)", "0", "1 (25.0)", "2 (40.0)", "1 (20.0)", "1 (20.0)"),
    Nausea = c("1 (20.0)", "1 (20.0)", "0", "0", "0", "1 (25.0)", "1 (20.0)", "1 (20.0)", "1 (20.0)"),
    Headache = c("0", "0", "1 (20.0)", "1 (25.0)", "1 (25.0)", "0", "1 (20.0)", "0", "1 (20.0)"), head = xo_h3),
  "t_ae_sev_soc_pt" = xo_case("t_ae_sev_soc_pt", c("  hierarchy: [AEDECOD]"),
    "Subjects with at least one TEAE" = c("1 (20.0)", "1 (20.0)", "1 (20.0)", "1 (25.0)", "1 (25.0)", "1 (25.0)"),
    Headache = c("0", "0", "1 (20.0)", "1 (25.0)", "1 (25.0)", "0"),
    Nausea = c("1 (20.0)", "1 (20.0)", "0", "0", "0", "1 (25.0)")),
  "t_ae_sev_soc_pt total" = xo_case("t_ae_sev_soc_pt", c("  hierarchy: [AEDECOD]", XO_TOTAL),
    "Subjects with at least one TEAE" = c("1 (20.0)", "1 (20.0)", "1 (20.0)", "1 (25.0)", "1 (25.0)", "1 (25.0)",
      "1 (20.0)", "1 (20.0)", "2 (40.0)"),
    Headache = c("0", "0", "1 (20.0)", "1 (25.0)", "1 (25.0)", "0", "1 (20.0)", "0", "1 (20.0)"),
    Nausea = c("1 (20.0)", "1 (20.0)", "0", "0", "0", "1 (25.0)", "1 (20.0)", "1 (20.0)", "1 (20.0)"), head = xo_h3),
  # (the third tier: the layouts' defaults for one kind of report; the AE tables read the made-up AEREL, AEACN and AESDTH)
  "t_ae_overview" = xo_case("t_ae_overview", character(),
    "Any TEAE" = c("3 (60.0)", "3 (75.0)"), "Any treatment-related TEAE" = c("2 (40.0)", "2 (50.0)"),
    "Any serious TEAE" = c("2 (40.0)", "0"), "Any TEAE leading to discontinuation" = c("1 (20.0)", "1 (25.0)"),
    "Any TEAE with a fatal outcome" = c("0", "1 (25.0)")),
  "t_ae_overview total" = xo_case("t_ae_overview", XO_TOTAL,
    "Any TEAE" = c("3 (60.0)", "3 (75.0)", "4 (80.0)"), "Any treatment-related TEAE" = c("2 (40.0)", "2 (50.0)", "3 (60.0)"),
    "Any serious TEAE" = c("2 (40.0)", "0", "2 (40.0)"), "Any TEAE leading to discontinuation" = c("1 (20.0)", "1 (25.0)", "2 (40.0)"),
    "Any TEAE with a fatal outcome" = c("0", "1 (25.0)", "1 (20.0)")),
  "t_ae_soc_pt" = xo_case("t_ae_soc_pt", character(),
    "Subjects with at least one TEAE" = c("3 (60.0)", "3 (75.0)"), GASTRO = c("2 (40.0)", "2 (50.0)"),
    Nausea = c("2 (40.0)", "1 (25.0)"), Vomiting = c("0", "1 (25.0)"), NERVOUS = c("1 (20.0)", "2 (50.0)"),
    Headache = c("1 (20.0)", "2 (50.0)")),
  "t_ae_soc_pt total" = xo_case("t_ae_soc_pt", XO_TOTAL,
    "Subjects with at least one TEAE" = c("3 (60.0)", "3 (75.0)", "4 (80.0)"),
    GASTRO = c("2 (40.0)", "2 (50.0)", "4 (80.0)"), Nausea = c("2 (40.0)", "1 (25.0)", "3 (60.0)"),
    Vomiting = c("0", "1 (25.0)", "1 (20.0)"), NERVOUS = c("1 (20.0)", "2 (50.0)", "2 (40.0)"),
    Headache = c("1 (20.0)", "2 (50.0)", "2 (40.0)")),
  "t_ae_ser_soc_pt" = xo_case("t_ae_ser_soc_pt", character(),
    "Subjects with at least one serious TEAE" = c("2 (40.0)", "0"), GASTRO = c("1 (20.0)", "0"),
    Nausea = c("1 (20.0)", "0"), NERVOUS = c("1 (20.0)", "0"), Headache = c("1 (20.0)", "0")),
  "t_ae_ser_soc_pt total" = xo_case("t_ae_ser_soc_pt", XO_TOTAL,
    "Subjects with at least one serious TEAE" = c("2 (40.0)", "0", "2 (40.0)"), GASTRO = c("1 (20.0)", "0", "1 (20.0)"),
    Nausea = c("1 (20.0)", "0", "1 (20.0)"), NERVOUS = c("1 (20.0)", "0", "1 (20.0)"), Headache = c("1 (20.0)", "0", "1 (20.0)")),
  "t_ae_related_soc_pt" = xo_case("t_ae_related_soc_pt", character(),
    "Subjects with at least one treatment-related TEAE" = c("2 (40.0)", "2 (50.0)"), GASTRO = c("1 (20.0)", "0"),
    Nausea = c("1 (20.0)", "0"), NERVOUS = c("1 (20.0)", "2 (50.0)"), Headache = c("1 (20.0)", "2 (50.0)")),
  "t_ae_related_soc_pt total" = xo_case("t_ae_related_soc_pt", XO_TOTAL,
    "Subjects with at least one treatment-related TEAE" = c("2 (40.0)", "2 (50.0)", "3 (60.0)"),
    GASTRO = c("1 (20.0)", "0", "1 (20.0)"), Nausea = c("1 (20.0)", "0", "1 (20.0)"),
    NERVOUS = c("1 (20.0)", "2 (50.0)", "2 (40.0)"), Headache = c("1 (20.0)", "2 (50.0)", "2 (40.0)")),
  "t_ae_disc_soc_pt" = xo_case("t_ae_disc_soc_pt", character(),
    "Subjects with at least one TEAE leading to discontinuation" = c("1 (20.0)", "1 (25.0)"), GASTRO = c("0", "1 (25.0)"),
    Nausea = c("0", "1 (25.0)"), NERVOUS = c("1 (20.0)", "0"), Headache = c("1 (20.0)", "0")),
  "t_ae_disc_soc_pt total" = xo_case("t_ae_disc_soc_pt", XO_TOTAL,
    "Subjects with at least one TEAE leading to discontinuation" = c("1 (20.0)", "1 (25.0)", "2 (40.0)"),
    GASTRO = c("0", "1 (25.0)", "1 (20.0)"), Nausea = c("0", "1 (25.0)", "1 (20.0)"),
    NERVOUS = c("1 (20.0)", "0", "1 (20.0)"), Headache = c("1 (20.0)", "0", "1 (20.0)")),
  "t_lab_by_visit" = xo_case("t_lab_by_visit", c("  population: SAF", "  param: [ALT]", XO_WEEK1),
    n = c("5", "5", "4", "4"), Median = c("50.0", "10.0", "55.0", "25.0"), "Min, Max" = c("30, 60", "0, 30", "20, 80", "0, 30")),
  "t_lab_by_visit total" = xo_case("t_lab_by_visit", c("  population: SAF", "  param: [ALT]", XO_WEEK1, XO_TOTAL),
    stop = "a Total column of values isn't possible"),
  "t_vs_by_visit" = xo_case("t_vs_by_visit", c("  population: SAF", "  param: [DIABP]", XO_WEEK1),
    n = c("5", "5", "4", "4"), Median = c("50.0", "10.0", "55.0", "25.0"), "Min, Max" = c("30, 60", "0, 30", "20, 80", "0, 30")),
  "t_vs_by_visit total" = xo_case("t_vs_by_visit", c("  population: SAF", "  param: [DIABP]", XO_WEEK1, XO_TOTAL),
    stop = "a Total column of values isn't possible"),
  "t_by_visit" = xo_case("t_by_visit", c("  from: ADLB", "  population: SAF", "  param: [ALT]", XO_WEEK1),
    n = c("5", "5", "4", "4"),
    "Mean (SD)" = c("44.00 (13.416)", "14.00 (15.166)", "52.50 (25.000)", "20.00 (14.142)"),
    Median = c("50.0", "10.0", "55.0", "25.0"), "Min, Max" = c("30, 60", "0, 30", "20, 80", "0, 30"), head = xo_h2),
  "t_by_visit total" = xo_case("t_by_visit",
    c("  from: ADLB", "  population: SAF", "  param: [ALT]", XO_WEEK1, XO_TOTAL),
    stop = "a Total column of values isn't possible"),
  "t_shift" = xo_case("t_shift", c("  from: ADLB", "  post_total: true", XO_WEEK1),
    HIGH = c("1 (20.0)", "0", "1 (20.0)", "1 (25.0)", "0", "1 (25.0)"),
    NORMAL = c("2 (40.0)", "2 (40.0)", "4 (80.0)", "2 (50.0)", "1 (25.0)", "3 (75.0)"),
    Total = c("3 (60.0)", "2 (40.0)", "5 (100)", "3 (75.0)", "1 (25.0)", "4 (100)"), head = xo_h2),
  # (S3 goes Normal to Normal under Drug A, Normal to High under Drug B)
  "t_shift total" = xo_case("t_shift", c("  from: ADLB", "  post_total: true", XO_WEEK1, XO_TOTAL),
    stop = paste("report XO, ANRIND by BNRIND: a subject can stand in more than one row under different treatments",
                 "(1 does, the first: S3); leave out total: true")),
  "t_shift total, S3 left out" = xo_case("t_shift", c("  from: ADLB", "  post_total: true",
    "  where: !r AVISIT == \"Week 1\" & USUBJID != \"S3\"", XO_TOTAL),
    HIGH = c("1 (20.0)", "0", "1 (20.0)", "1 (25.0)", "0", "1 (25.0)", "1 (20.0)", "0", "1 (20.0)"),
    NORMAL = c("2 (40.0)", "1 (20.0)", "3 (60.0)", "1 (25.0)", "1 (25.0)", "2 (50.0)", "2 (40.0)", "1 (20.0)", "3 (60.0)"),
    Total = c("3 (60.0)", "1 (20.0)", "4 (80.0)", "2 (50.0)", "1 (25.0)", "3 (75.0)", "3 (60.0)", "1 (20.0)", "4 (80.0)"),
    head = xo_h3),
  "t_lab_shift" = xo_case("t_lab_shift", c("  param: [ALT]", XO_WEEK1), stop = "has several treatments"),
  "t_lab_shift total" = xo_case("t_lab_shift", c("  param: [ALT]", XO_WEEK1, XO_TOTAL), stop = "has several treatments"),
  "t_lab_shift_grade" = xo_case("t_lab_shift_grade", c("  param: [ALT]", "  direction: high"),
    "Not High" = c("1 (20.0)", "2 (40.0)", "1 (20.0)", "0", "0", "4 (80.0)", "1 (25.0)", "2 (50.0)", "0", "0", "0", "3 (75.0)"),
    "1" = c("0", "1 (20.0)", "0", "0", "0", "1 (20.0)", "0", "0", "1 (25.0)", "0", "0", "1 (25.0)"),
    Total = c("1 (20.0)", "3 (60.0)", "1 (20.0)", "0", "0", "5 (100)", "1 (25.0)", "2 (50.0)", "1 (25.0)", "0", "0", "4 (100)")),
  "t_response" = xo_case("t_response", c("  population: SAF", "  param: BOR"), row = "adrs_sub",
    stop = "has several treatments"),
  "t_survival" = xo_case("t_survival", c("  population: SAF", "  param: OS", "  times: [6]"), row = "adtte_sub",
    Events = c("3 (60.0)", "2 (50.0)"), Censored = c("2 (40.0)", "2 (50.0)"),
    "Median (95% CI)" = c("9.0 (5.0, NE)", "6.0 (3.0, NE)"),
    "6 months" = c("80.0 (20.4, 96.9)", "37.5 (1.1, 80.8)")),
  "t_pk_conc" = xo_case("t_pk_conc", c("  population: SAF", "  across: ATPT"), row = "pc_sub", N = c("5", "4")),
  "t_listing_summary" = xo_case("t_listing_summary",
    c("  population: SAF", "  from: ADLB", "  across: PARAMCD", XO_WEEK1), n = c("5", "4"),
    "Mean (SD)" = c("44.00 (13.416)", "52.50 (25.000)")),
  "t_summary" = xo_case("t_summary", c("  population: SAF", "  continuous: [AGE]", "  categorical: [SEX]"),
    row = NA, n = c("5", "4"), "Mean (SD)" = c("50.0 (15.81)", "45.0 (12.91)"), F = c("3 (60.0)", "2 (50.0)"),
    M = c("2 (40.0)", "2 (50.0)")),
  "t_summary total" = xo_case("t_summary", c("  population: SAF", "  categorical: [SEX]", XO_TOTAL), row = NA,
    F = c("3 (60.0)", "2 (50.0)", "3 (60.0)"), M = c("2 (40.0)", "2 (50.0)", "2 (40.0)")),
  "t_summary values total" = xo_case("t_summary", c("  population: SAF", "  continuous: [AGE]", XO_TOTAL), row = NA,
    stop = "a Total column of values isn't possible"),
  "t_dm_baseline" = xo_case("t_dm_baseline", c("  population: SAF", "  continuous: [AGE]", "  categorical: [SEX]"),
    row = NA, n = c("5", "4"), Female = c("3 (60.0)", "2 (50.0)")),
  "t_dm_baseline total" = xo_case("t_dm_baseline",
    c("  population: SAF", "  continuous: ~", "  categorical: [SEX]", XO_TOTAL), row = NA,
    Female = c("3 (60.0)", "2 (50.0)", "3 (60.0)"), Male = c("2 (40.0)", "2 (50.0)", "2 (40.0)")),
  "t_disposition" = xo_case("t_disposition", c("  population: SAF", "  categorical: [EOTSTT, DCTREAS]"), row = NA,
    COMPLETED = c("4 (80.0)", "3 (75.0)"), DISCONTINUED = c("1 (20.0)", "1 (25.0)"),
    "ADVERSE EVENT" = c("1 (20.0)", "0"), "WITHDRAWAL BY SUBJECT" = c("0", "1 (25.0)")),
  "t_disposition" = xo_case("t_disposition", c("  population: SAF", "  categorical: [EOTSTT, DCTREAS]"), row = NA,
    COMPLETED = c("4 (80.0)", "3 (75.0)"), DISCONTINUED = c("1 (20.0)", "1 (25.0)"),
    "ADVERSE EVENT" = c("1 (20.0)", "0"), "WITHDRAWAL BY SUBJECT" = c("0", "1 (25.0)")),
  # (S3 completed Drug A and stopped Drug B: no one row of the Total is its)
  "t_disposition total" = xo_case("t_disposition", c("  population: SAF", "  categorical: [EOTSTT, DCTREAS]", XO_TOTAL), row = NA,
    stop = paste("report XO, EOTSTT: a subject can stand in more than one row under different treatments",
                 "(1 does, the first: S3); leave out total: true")),
  "sample_dm_fn" = xo_case("sample_dm_fn", c("  population: SAF", XO_DM), row = NA,
    F = c("3 (60.0)", "2 (50.0)"), M = c("2 (40.0)", "2 (50.0)")),
  "sample_dm_fn total" = xo_case("sample_dm_fn", c("  population: SAF", XO_DM, XO_TOTAL), row = NA,
    stop = "sample_dm_ard_rows(): a Total column isn't possible here"),
  "sample_dm_rows" = xo_case("sample_dm_rows", c("  population: SAF", XO_DM), row = NA,
    F = c("3 (60.0)", "2 (50.0)"), M = c("2 (40.0)", "2 (50.0)")),
  "sample_dm_rows total" = xo_case("sample_dm_rows", c("  population: SAF", XO_DM, XO_TOTAL), row = NA,
    stop = "sample_dm_ard_rows(): a Total column isn't possible here"),
  "sample_shift_fn" = xo_case("sample_shift_fn", c("  from: ADLB", "  post_total: true", XO_WEEK1, XO_SHIFT),
    HIGH = c("1 (20.0)", "0", "1 (20.0)", "1 (25.0)", "0", "1 (25.0)"),
    NORMAL = c("2 (40.0)", "2 (40.0)", "4 (80.0)", "2 (50.0)", "1 (25.0)", "3 (75.0)"), head = xo_h2),
  "sample_shift_fn total" = xo_case("sample_shift_fn", c("  from: ADLB", XO_WEEK1, XO_SHIFT, XO_TOTAL),
    stop = "sample_shift_ard(): a Total column isn't possible here"),
  "t_event page" = xo_case("t_event", c("  from: ADAE", "  page_by: SEX", XO_EVENTS[1:3]),
    stop = "A subject under several treatments has a row for each: such a report has no page_by")
)

xo_lines <- function(template, args, row, kind = "table") {
  c("spec_version: 3", paste("kind:", kind), "label: Crossover", "template:", paste0("  name: tflspec_v1/", template),
    if (!is.na(row)) "  subject_from: ADPER", "  by: [TRTA]", args, "data:",
    if (is.na(row)) "  - {id: adsl_sub, from: ADPER}" else sprintf("  - {id: %s, subjects_by: [USUBJID, TRTA]}", row),
    if (kind != "figure") "content: []")
}

test_that("SR1499 SR1502 SR1507 SR1519 SR1521: crossover tables print the counts by hand, or stop, in any order of the records", {
  skip_on_cran()
  for (p in c("haven", "ratesci")) skip_if_not_installed(p)
  sq <- function(x) trimws(gsub(" +", " ", x))
  for (reverse in c(FALSE, TRUE)) {
    d <- xo_study(withr::local_tempdir(), reverse = reverse)
    for (n in names(xo_cases)) {
      o <- xo_cases[[n]]
      info <- paste0(n, if (reverse) ", records reversed")
      x <- pg_run(d, xo_lines(o$template, o$args, o$row), "XO")
      if (!is.null(o$stop)) {
        expect_match(if (is.null(x$stop)) "a table" else x$stop, o$stop, fixed = TRUE, info = info)
        next
      }
      expect_null(x$stop, info = info)
      for (l in names(o$cells)) {
        hit <- Filter(function(r) identical(sq(r[1L]), l), x$rows)
        got <- as.character(Filter(nzchar, sq(unlist(lapply(hit, function(r) r[-1L])))))
        # (a page a group: the pages stand in the records' order)
        if (reverse && o$template %in% c("t_pk_conc", "t_listing_summary")) got <- rev(got)
        expect_identical(got, o$cells[[l]], info = paste(info, l))
      }
      all <- sub(" n \\(%\\)$", "", sq(unlist(x$rows)))
      for (h in o$head) expect_true(any(startsWith(all, h)), info = paste(info, h))
    }
  }
})

# The numbers behind a figure (its ARD), a column each group: by hand the same as the tables'
xo_figures <- list(
  f_trend = list(args = c("  from: ADLB", "  population: SAF", "  param: ALT", "  value: AVAL", XO_WEEK1), row = "rec_sub",
                 ard = list(ALT = list(N = c(5, 4), mean = c(44, 52.5)))),
  f_box = list(args = c("  from: ADLB", "  population: SAF", "  param: ALT", "  value: AVAL", XO_WEEK1), row = "rec_sub",
               ard = list(ALT = list(N = c(5, 4), median = c(50, 55)))),
  # (its curve is drawn already when the figure is put together: only its numbers can be read)
  f_km = list(args = c("  population: SAF", "  param: OS", "  summary_stats: [n, events, median]"), row = "adtte_sub",
              ard = list(EVENTS = list(n = c(3, 2), N = c(5, 4)), KM = list(estimate = c(9, 6)))),
  f_km_fn = list(args = c("  population: SAF", "  param: OS"), row = "adtte_sub", curve = TRUE),
  sample_km_fn = list(args = c("  population: SAF", "  param: OS", "  risktable: false"), row = "adtte_sub", curve = TRUE),
  sample_km_hybrid = list(args = c("  population: SAF", "  param: OS", "  risktable: false"), row = "adtte_sub", curve = TRUE),
  f_rate_plot = list(args = c("  from: ADAE", "  population: SAF", "  row_var: AEDECOD", "  ref_group: Drug A"), row = "rec_sub",
                     stop = XO_RD),
  "f_rate_plot events" = list(args = c("  from: ADAE", "  population: SAF", XO_EVENTS[1:3], "  ref_group: Drug A"), row = "rec_sub",
                              stop = XO_RD),
  f_forest_hr = list(args = c("  population: SAF", "  param: OS", "  ref_group: Drug A", "  subgroup_vars: [SEX]", "  conditions:",
                              "    - {subgroup: SEX, subgroup_lvl: F, where: !r SEX == \"F\"}"), row = "adtte_sub",
                     stop = sub("risk difference", "hazard ratio", XO_RD, fixed = TRUE)),
  f_scatter_ref = list(args = c("  from: ADLB", "  x: BASE", "  y: AVAL", XO_WEEK1), row = "rec_sub",
                       stop = "Each subject must have one record to draw: 4 subjects have more than one")
)
# The curves by hand: Drug A, 5 6+ 7 8+ 9, and Drug B, 3 5+ 6 9+
xo_curve <- data.frame(strata = rep(c("Drug A", "Drug B"), c(6, 5)), time = c(0, 5, 6, 7, 8, 9, 0, 3, 5, 6, 9),
                       estimate = c(1, 0.8, 0.8, 0.8 * 2 / 3, 0.8 * 2 / 3, 0, 1, 0.75, 0.75, 0.375, 0.375),
                       n.risk = c(5, 5, 4, 3, 2, 1, 4, 4, 3, 2, 1))

test_that("SR1499: every template of the series has its crossover cases: a new one fails here until it has", {
  done <- c(vapply(xo_cases, function(o) o$template, ""), sub(" .*$", "", names(xo_figures)), "l_records")
  expect_setequal(xo_templates(), unique(unname(done)))
  # (and a table that offers a Total has a case with it)
  total <- vapply(xo_templates(), function(t) "total" %in% tfl_arg_defs(template = paste0("tflspec_v1/", t))$name, NA)
  with <- vapply(Filter(function(o) XO_TOTAL %in% o$args, xo_cases), function(o) o$template, "")
  expect_setequal(names(total)[total], unique(unname(with)))
})

test_that("SR1502: the figures' numbers are each group's own, or the figure stops, in any order of the records", {
  skip_on_cran()
  for (p in c("haven", "ratesci", "ggsurvfit", "survival", "cardx", "broom.helpers")) skip_if_not_installed(p)
  for (reverse in c(FALSE, TRUE)) {
    d <- xo_study(withr::local_tempdir(), reverse = reverse)
    for (n in names(xo_figures)) {
      o <- xo_figures[[n]]
      info <- paste0(n, if (reverse) ", records reversed")
      l <- xo_lines(sub(" .*$", "", n), o$args, o$row, "figure")
      ggplot2::set_last_plot(NULL)
      x <- pg_run(d, l, "XO")
      if (!is.null(o$stop)) {
        expect_match(if (is.null(x$stop)) "a figure" else x$stop, o$stop, fixed = TRUE, info = info)
        next
      }
      expect_null(x$stop, info = info)
      if (isTRUE(o$curve)) {
        # (the figure drawn last; without a table under it: a figure put together has its parts drawn)
        g <- ggplot2::last_plot()
        if (!is.data.frame(g$data)) g <- NULL
        expect_false(is.null(g), info = info)
        got <- as.data.frame(g$data)[c("strata", "time", "estimate", "n.risk")]
        got$strata <- as.character(got$strata)
        expect_equal(got[order(got$strata, got$time), ], xo_curve, ignore_attr = TRUE, info = info)
      }
      if (!length(o$ard)) next
      f <- file.path(d, "spec", "outputs", "XO.yml")
      writeLines(c("id: XO", l), f)
      a <- suppressMessages(suppressWarnings(tfl_build_ard(tfl_read_study_spec(d), dir = d, output_id = "XO", save = FALSE)))
      a <- as.data.frame(a)
      one <- function(v) vapply(seq_len(nrow(a)), function(i) if (is.null(v[[i]])) "" else paste(unlist(v[[i]]), collapse = "/"), "")
      key <- paste(one(a$group1_level), one(a$variable_level))
      for (id in names(o$ard)) for (s in names(o$ard[[id]])) {
        at <- a$analysis_id %in% id & a$stat_name %in% s
        if (id != "BIGN") at <- at & grepl("^Drug", key)
        v <- unlist(a$stat[at])[order(key[at])]
        expect_equal(as.numeric(v), o$ard[[id]][[s]], info = paste(info, id, s))
      }
    }
  }
})

test_that("SR1521: f_rate_plot, a figure of risk differences, stops; two groups with a subject of their own don't", {
  skip_on_cran()
  for (p in c("haven", "ratesci")) skip_if_not_installed(p)
  d <- xo_study(withr::local_tempdir())
  for (rows in list("  row_var: AEDECOD", XO_EVENTS[1:3])) {
    x <- pg_run(d, xo_lines("f_rate_plot", c("  from: ADAE", "  population: SAF", rows, "  ref_group: Drug A"), "rec_sub", "figure"), "XO")
    expect_match(if (is.null(x$stop)) "a figure" else x$stop, XO_RD, fixed = TRUE)
    expect_match(x$stop, "Leave out ref_group: a table's counts and percentages print without it", fixed = TRUE)
  }
  # one treatment kept of each subject, Drug A of S1 and S5, Drug B of S2, S3 and S4: nobody is in both, so it draws
  one <- "    where: !r (TRTA == \"Drug A\") == (USUBJID %in% c(\"S1\", \"S5\"))"
  for (rows in list("  row_var: AEDECOD", XO_EVENTS[1:3])) {
    l <- xo_lines("f_rate_plot", c("  from: ADAE", "  population: SAF", rows, "  ref_group: Drug A"), "rec_sub", "figure")
    l <- c(l, "  - id: adsl_sub", one)
    expect_null(pg_run(d, l, "XO")$stop)
    writeLines(c("id: XO", l), file.path(d, "spec", "outputs", "XO.yml"))
    a <- as.data.frame(suppressMessages(suppressWarnings(tfl_build_ard(tfl_read_study_spec(d), dir = d, output_id = "XO", save = FALSE))))
    one_of <- function(v) vapply(v, function(z) if (is.null(z)) "" else as.character(z[[1L]]), "")
    a$row <- ifelse(grepl("RATE$", a$analysis_id), one_of(a$variable_level), sub("^RD_", "", a$analysis_id))
    # Headache: S1 of 2, S2 of 3; Nausea: S5 of 2, S3 of 3; any: 2 of 2, S2 and S3 of 3; serious: S1 and S5 of 2, none of 3
    want <- if (length(rows) == 1L) list(Headache = c(1, 1), Nausea = c(1, 1)) else list(ANY = c(2, 2), SER = c(2, 0))
    for (r in names(want)) {
      n <- a[a$row == r & a$stat_name %in% "n" & grepl("^(RATE|ANY|SER)$", a$analysis_id), ]
      expect_equal(unlist(n$stat[order(one_of(n$group1_level))]), want[[r]], info = r)
      d1 <- a[a$row == r & a$stat_name %in% "estimate" & startsWith(a$analysis_id, "RD_"), ]
      expect_equal(unname(unlist(d1$stat)), want[[r]][2L] / 3 - want[[r]][1L] / 2, info = r)
    }
  }
  # by the data: groups Low and All drug share S1 and S2, Placebo has S3 and S4 for itself
  e <- .helpers_env()
  s <- data.frame(USUBJID = c("S1", "S2", "S1", "S2", "S5", "S3", "S4"), G = rep(c("Low", "All drug", "Placebo"), c(2, 3, 2)),
                  PG = "1", AT = c(TRUE, FALSE, TRUE, FALSE, TRUE, FALSE, TRUE), TERM = "Headache")
  cnt <- function(s) e$ard_or_none(s, cards::ard_tabulate_value, by = G, variables = AT, value = list(AT = TRUE))
  hier <- function(s, r = s[s$AT, ]) e$ard_hierarchical_or_none(r, by = G, variables = TERM, denominator = s, id = USUBJID, over_variables = TRUE)
  for (ard in list(cnt(s), hier(s), dplyr::bind_rows(cnt(s), hier(s)))) {
    expect_true("tfl_apart" %in% names(ard))
    rd <- e$ard_risk_diff_each(ard, "Placebo")
    expect_false("tfl_apart" %in% names(rd))
    expect_setequal(rd$compare, c("Low", "All drug"))
    expect_error(e$ard_risk_diff(ard, "Low", "All drug"), "2 subjects stand in more than one of them (the first: S1)", fixed = TRUE)
    expect_false("tfl_apart" %in% names(e$tag_ard(ard, "R", "A")))
  }
  # no record at all (0 and 0, a row all the same); a page: S1 has Low on one page and All drug on the other
  expect_error(e$ard_risk_diff(hier(s, s[0L, ]), "Low", "All drug"), "2 subjects stand")
  s$PG[s$G == "All drug"] <- "2"
  two <- rbind(s, transform(s[c(1, 5), ], USUBJID = c("S8", "S9"), PG = c("2", "1")))
  pages <- e$ard_or_none(two, cards::ard_tabulate_value, by = c(PG, G), variables = AT, value = list(AT = TRUE))
  expect_s3_class(e$ard_risk_diff(pages, "Low", "All drug", page = "PG"), "card")
  # one row a subject: the ARD is the function's own
  one <- s[!duplicated(s$USUBJID), ]
  expect_identical(names(cnt(one)), names(cards::ard_tabulate_value(one, by = G, variables = AT, value = list(AT = TRUE))))
  expect_false("tfl_apart" %in% names(hier(one)))
  # ... and its difference says nothing of a column that is not there
  expect_no_warning(e$ard_risk_diff_each(cnt(one), "Placebo"))
})

test_that("SR1522: a difference of adjusted means without the subject in the model stops and names the way that has it", {
  skip_if_not_installed("emmeans")
  e <- .helpers_env()
  x <- data.frame(USUBJID = rep(paste0("S", 1:6), 2), TRTA = rep(c("A", "B"), each = 6), APERIOD = rep(c("1", "2", "2", "1"), 3),
                  BASE = c(5, 7, 6, 9, 8, 4, 6, 7, 7, 8, 9, 4), CHG = c(1, 4, 2, 6, 3, 5, 4, 6, 6, 8, 7, 7))
  says <- "compares the groups of TRTA as different subjects, and 6 subjects stand in more than one of them (the first: S1)"
  lm1 <- function(d, f, ...) suppressWarnings(e$ard_adjusted_means(d, f, ref_group = "A", ...))
  err <- expect_error(lm1(x, CHG ~ TRTA + BASE), says, fixed = TRUE)
  expect_match(conditionMessage(err), "method: regression (args: formula = CHG ~ TRTA + BASE + USUBJID)", fixed = TRUE)
  expect_s3_class(lm1(x, CHG ~ TRTA + APERIOD + USUBJID), "card")
  expect_s3_class(lm1(x[!duplicated(x$USUBJID) | x$USUBJID == "S9", ] |> transform(TRTA = rep(c("A", "B"), 3)), CHG ~ TRTA + BASE), "card")
  # two groups that share subjects, each against the control group of others: no stop
  y <- rbind(transform(x, TRTA = ifelse(TRTA == "A", "C", "B")), transform(x[1:6, ], USUBJID = paste0("P", 1:6)))
  expect_s3_class(lm1(y, CHG ~ TRTA + BASE), "card")
  expect_error(suppressWarnings(e$ard_adjusted_means(y, CHG ~ TRTA + BASE, ref_group = "B")), "6 subjects stand")
  # lsmeans and lsmeans_diff: the step the program has before them
  expect_error(e$two_groups(x, "TRTA", "DIFF"), paste("DIFF: the difference of the adjusted means", says), fixed = TRUE)
  expect_identical(e$means_over(x, "TRTA", "BASE", "LS"), x)
  expect_identical(e$two_groups(x, "TRTA", "DIFF", subject = TRUE), x)
  step <- function(m, f) paste(deparse(.lsmeans_step(list(method = m, analysis_id = "D", args = f))$args), collapse = "")
  expect_no_match(step("lsmeans_diff", "formula = CHG ~ TRTA + BASE"), "subject")
  for (f in c("formula = CHG ~ TRTA + USUBJID", "formula = CHG ~ TRTA + (1 | USUBJID)", "formula = CHG ~ TRTA + BASE, id = \"USUBJID\"")) {
    expect_match(step("lsmeans_diff", f), "subject", info = f)
    expect_no_match(step("lsmeans", sub("TRTA", "TRTA + APERIOD", f)), "subject", info = f)
  }
})

test_that("SR1522: lsmeans, whatever its formula: an error of the check, and the run goes on", {
  skip_on_cran()
  for (p in c("haven", "cardx", "emmeans")) skip_if_not_installed(p)
  d <- xo_study(withr::local_tempdir())
  forms <- c(L1 = "CHG ~ TRTA", L2 = "CHG ~ TRTA + BASE", L3 = "CHG ~ TRTA + USUBJID", D1 = "CHG ~ TRTA", D2 = "CHG ~ TRTA + USUBJID")
  for (id in names(forms)) writeLines(c(
    "spec_version: 3", paste("id:", id), "kind: table", "label: Means",
    "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}",
    "data:", "  - {id: adsl_sub, from: ADSL, population: SAF}",
    "  - {id: lb_sub, from: ADLB, subjects_in: adsl_sub, where: !r 'AVISIT == \"Week 1\" & USUBJID != \"S5\"'}",
    "analysis:", paste0("  - {id: LS, label: LS, method: ", if (startsWith(id, "L")) "lsmeans" else "lsmeans_diff",
                        ", data: lb_sub, args: !r 'formula = ", forms[[id]], ", method = \"lm\"'}"),
    "content:", "  - table_plan: {cols: [], rows: {level: variable_level}}"), file.path(d, "spec", "outputs", paste0(id, ".yml")))
  ck <- suppressMessages(suppressWarnings(tfl_check_spec(d)))
  ck <- ck[grepl("as different subjects", ck$message), ]
  expect_identical(ck$output_id, c("D1", "L1", "L2"))
  expect_identical(unique(ck$level), "error")
  expect_match(ck$message, "Put the subject in the model with method: regression", fixed = TRUE)
  run <- function(id) tryCatch({
    suppressMessages(suppressWarnings(tfl_build_ard(tfl_read_study_spec(d), dir = d, output_id = id, save = FALSE)))
    "made"
  }, error = conditionMessage)
  expect_identical(run("L1"), "made")
  expect_identical(run("L2"), "made")
  expect_match(run("D1"), "4 subjects stand in more than one of them", fixed = TRUE)
  expect_identical(run("D2"), "made")
})

test_that("SR1523: a test of independent groups on a subject's own treatments: the check warns and names the paired one", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- xo_study(withr::local_tempdir())
  rep1 <- function(id, method, more, where = "AVISIT == \"Week 1\"") writeLines(c(
    "spec_version: 3", paste("id:", id), "kind: table", "label: Tests",
    "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}",
    "data:", "  - {id: adsl_sub, from: ADSL, population: SAF}",
    paste0("  - {id: lb_sub, from: ADLB, subjects_in: adsl_sub, where: !r '", where, "'}"),
    "analysis:", paste0("  - {id: TEST, label: Test, method: ", method, ", data: lb_sub, ", more, "}"),
    "content:", "  - table_plan: {cols: [], rows: {level: variable_level}}"), file.path(d, "spec", "outputs", paste0(id, ".yml")))
  g <- "by: [TRTA], variables: [CHG]"
  rep1("T1", "ttest", g)
  rep1("T2", "wilcox", g)
  rep1("T3", "fisher", "by: [TRTA], variables: [ANRIND]")
  rep1("T4", "logrank", "args: !r 'formula = survival::Surv(AVAL) ~ TRTA'")
  rep1("T5", "kruskal", g)
  lm1 <- function(f, m = "\"lm\"") paste0("args: !r 'formula = ", f, ", method = ", m, "'")
  rep1("T6", "regression", lm1("CHG ~ BASE + TRTA + AVISIT"))
  glm1 <- function(rhs) paste0("args: !r 'formula = (AVAL > 45) ~ ", rhs, ", method = \"glm\", method.args = list(family = binomial)'")
  rep1("T7", "regression", glm1("TRTA"))
  # none: the paired one, the subject in the analysis, one treatment a subject in the data
  rep1("U1", "paired_ttest", paste0(g, ", args: !r 'id = USUBJID'"))
  rep1("U2", "cmh", "by: [TRTA], variables: [ANRIND], strata: [USUBJID]")
  rep1("U3", "ttest", g, "(TRTA == \"Drug A\") == (USUBJID %in% c(\"S1\", \"S5\"))")
  rep1("U4", "regression", lm1("CHG ~ TRTA + BASE + USUBJID"))
  rep1("U5", "regression", glm1("TRTA + USUBJID"))
  ck <- suppressMessages(suppressWarnings(tfl_check_spec(d)))
  ck <- ck[grepl("as different subjects|as independent", ck$message), ]
  expect_identical(ck$output_id, paste0("T", 1:7))
  expect_identical(unique(ck$level), "warning")
  expect_match(ck$message[1L], paste("TEST: method ttest takes the groups of TRTA as different subjects, and 4 subjects stand in",
                                     "more than one of them (the first: S1)"), fixed = TRUE)
  way <- c("paired_ttest (args: id = USUBJID)", "paired_wilcox", "mcnemar_long", "strata(USUBJID)", "with USUBJID in its formula",
           "method regression takes the groups of TRTA as different subjects")
  for (i in 1:6) expect_match(ck$message[i], way[i], fixed = TRUE)
  expect_match(ck$message[6L], "A model with the subject has the pairs", fixed = TRUE)
  # (glm: what it does, and no way named)
  expect_match(ck$message[7L], paste("method regression with glm takes a subject's records in the groups of TRTA as independent, and",
                                     "4 subjects stand in more than one of them"), fixed = TRUE)
  expect_match(ck$message[7L], "its p-value or interval would be wrong\\.$")
})

test_that("SR1502: a listing's records stand under their own treatment (l_records)", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- xo_study(withr::local_tempdir())
  x <- pg_run(d, xo_lines("l_records", c("  from: ADAE", "  columns:", "    - {vars: [USUBJID], label: Subject}",
                                         "    - {vars: [AEDECOD], label: Event}"), "lst_sub", "listing"), "XO")
  expect_null(x$stop)
  got <- vapply(Filter(function(r) grepl("^S[1-5]$", trimws(r[1L])), x$rows), function(r) paste(Filter(nzchar, trimws(r)), collapse = " "), "")
  # (Drug A's page, then Drug B's)
  expect_identical(got, c("S1 Headache", "S1 Headache", "S2 Nausea", "S5 Nausea",
                          "S1 Headache", "S1 Vomiting", "S2 Headache", "S3 Nausea", "S3 Nausea"))
})

test_that("SR1507: a Total over values stops when a subject has several treatments, the Check says it before", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- xo_study(withr::local_tempdir())
  says <- "a Total column of values isn't possible here: 4 subjects have values under several groups of TRTA"
  l <- xo_lines("t_by_visit", c("  from: ADLB", "  population: SAF", "  param: [ALT]", XO_WEEK1, XO_TOTAL), "rec_sub")
  expect_match(pg_run(d, l, "XO")$stop, says, fixed = TRUE)
  writeLines(c("id: XO", l), file.path(d, "spec", "outputs", "XO.yml"))
  ck <- suppressMessages(suppressWarnings(tfl_check_spec(d)))
  expect_true(any(ck$level == "error" & grepl(says, ck$message, fixed = TRUE)))
  s <- pg_run(d, c("spec_version: 3", "kind: table", "label: Crossover", "template:", "  name: tflspec_v1/t_summary", "  by: [TRTA]",
                   "  population: SAF", "  continuous: [AGE]", "  total: true", "data:", "  - {id: adsl_sub, from: ADPER}", "content: []"), "XO")
  expect_match(s$stop, says, fixed = TRUE)
})

test_that("SR1520: a hazard ratio or a log-rank test of a subject's own treatments stops; each group's numbers stay", {
  skip_on_cran()
  for (p in c("haven", "cardx", "survival", "ggsurvfit", "broom.helpers")) skip_if_not_installed(p)
  d <- xo_study(withr::local_tempdir())
  sv <- c("  population: SAF", "  param: OS")
  run <- function(t, args, kind = "table") {
    x <- pg_run(d, xo_lines(t, c(sv, args), "adtte_sub", kind), "XO")
    if (is.null(x$stop)) "made" else x$stop
  }
  hr <- "The hazard ratio compares the groups of TRTA as different subjects, and 4 subjects stand in more than one"
  lr <- sub("hazard ratio", "log-rank test", hr, fixed = TRUE)
  ref <- "  ref_group: Drug A"
  expect_match(run("t_survival", c(ref, "  rows: [events, median, hr]")), hr, fixed = TRUE)
  expect_match(run("t_survival", c(ref, "  rows: [events, median, pvalue]")), lr, fixed = TRUE)
  expect_identical(run("t_survival", "  rows: [events, median]"), "made")
  expect_match(run("f_km", c(ref, "  summary_stats: [n, hr]"), "figure"), hr, fixed = TRUE)
  expect_match(run("f_km", "  summary_stats: [n, pvalue]", "figure"), lr, fixed = TRUE)
  expect_identical(run("f_km", "  summary_stats: [n, events, median]", "figure"), "made")
  forest <- c("  subgroup_vars: [SEX]", "  conditions:", "    - {subgroup: SEX, subgroup_lvl: F, where: !r SEX == \"F\"}")
  expect_match(run("f_forest_hr", c(ref, forest), "figure"), hr, fixed = TRUE)
  # the subject in the model, one row a subject, a treatment that changes in time: no stop
  f <- .helpers_env()$apart_subjects
  t2 <- data.frame(USUBJID = c("S1", "S2", "S1"), TRTA = c("A", "A", "B"), T0 = 0, T1 = 1:3, EV = 1)
  expect_error(f(t2, survival::Surv(T1, EV) ~ TRTA, "X"), "1 subject stands in more than one")
  expect_identical(f(t2, survival::Surv(T1, EV) ~ TRTA + strata(USUBJID), "X"), t2)
  expect_identical(f(t2, survival::Surv(T1, EV) ~ TRTA, "X", "cluster"), t2)
  # (each group against the reference: S1 in two others is no matter, S1 in the reference is)
  t3 <- rbind(t2, data.frame(USUBJID = "S3", TRTA = "P", T0 = 0, T1 = 4, EV = 1))
  expect_identical(f(t3, survival::Surv(T1, EV) ~ TRTA, "X", ref = "P"), t3)
  expect_error(f(t3, survival::Surv(T1, EV) ~ TRTA, "X", ref = "A"), "1 subject stands in more than one")
  expect_identical(f(t2, survival::Surv(T0, T1, EV) ~ TRTA, "X"), t2)
  expect_identical(f(t2[1:2, ], survival::Surv(T1, EV) ~ TRTA, "X"), t2[1:2, ])
})

test_that("SR1499: ADSL itself with a row for each treatment, no `subjects_by`: the groups count, a Total stops", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- xo_study(withr::local_tempdir())
  adsl <- haven::read_xpt(file.path(d, "adam", "adsl.xpt"))
  adper <- haven::read_xpt(file.path(d, "adam", "adper.xpt"))
  add <- setdiff(names(adsl), names(adper))
  haven::write_xpt(cbind(adper, adsl[match(adper$USUBJID, adsl$USUBJID), add]), file.path(d, "adam", "adsl.xpt"))
  two <- list(t_summary = "  categorical: [SEX]", t_dm_baseline = c("  continuous: ~", "  categorical: [SEX]"),
              t_disposition = "  categorical: [EOTSTT, DCTREAS]", sample_dm_fn = XO_DM, sample_dm_rows = XO_DM)
  says <- "report XO: no Total column here: 4 subjects stand under several values of TRTA, and the Total would count them"
  own <- "sample_dm_ard_rows(): a Total column isn't possible here: 4 subjects"
  for (t in names(two)) {
    l <- c("spec_version: 3", "kind: table", "label: Crossover", "template:", paste0("  name: tflspec_v1/", t), "  population: SAF",
           "  by: [TRTA]", two[[t]])
    x <- pg_run(d, c(l, "content: []"), "XO")
    expect_null(x$stop, info = t)
    row <- switch(t, t_dm_baseline = "Female", t_disposition = "COMPLETED", "F")
    expect_identical(pg_row(x, row), if (t == "t_disposition") c("4 (80.0)", "3 (75.0)") else c("3 (60.0)", "2 (50.0)"), info = t)
    y <- pg_run(d, c(l, XO_TOTAL, "content: []"), "XO")
    # (the samples' own function stops first)
    expect_match(if (is.null(y$stop)) "a table" else y$stop, if (startsWith(t, "sample_")) own else says,
                 fixed = TRUE, info = t)
  }
  # a header that shows no N: the written program stops too (it reads BIGN for the Total alone)
  l <- c("spec_version: 3", "kind: table", "label: Crossover", "template:", "  name: tflspec_v1/t_summary", "  population: SAF",
         "  by: [TRTA]", "  continuous: ~", "  categorical: [SEX]", XO_TOTAL, "  col_header:",
         "    - {line: '1', cols: row_label, text: ' '}", "    - {line: '1', cols: .values, span: each, text: '{col}'}", "content: []")
  writeLines(c("id: XO", l), file.path(d, "spec", "outputs", "XO.yml"))
  withr::local_dir(d)
  st <- tfl_read_study_spec(d)
  run <- new.env(parent = globalenv())
  eval(parse(text = tfl_helpers_code(), encoding = "UTF-8"), envir = run)
  code <- suppressMessages(suppressWarnings(c(tfl_ard_code(st, output_id = "XO", save = FALSE, dir = d),
    tfl_content_code(tfl_resolve_output(tfl_read_output(file.path(d, "spec", "outputs", "XO.yml")), st)))))
  expect_error(suppressMessages(suppressWarnings(eval(parse(text = c("library(rtfreporter)", code)), envir = run))),
               says, fixed = TRUE)
  # an ordinary study's ARD has no such row
  e <- .helpers_env()
  a <- e$tag_ard(e$ard_or_none(adsl, cards::ard_tabulate, variables = SEX), "R", "BIGN")
  expect_false("N_twice" %in% a$stat_name)
  expect_null(attr(a, "tfl_twice"))
})

test_that("SR1507: one_category(): a subject's category under two treatments stops the Total only when it differs", {
  f <- .helpers_env()$one_category
  d <- data.frame(USUBJID = c("S1", "S2", "S1", "S2"), TRTA = c("A", "A", "B", "B"), SEX = c("F", "M", "F", "M"),
                  END = c("DONE", "DONE", "DONE", NA))
  expect_identical(f(d, "USUBJID", "TRTA", "SEX", "report R"), d)
  expect_error(f(d, "USUBJID", "TRTA", c("SEX", "END"), "report R"), "report R, END: a subject can stand in more than one row", fixed = TRUE)
  # (records: a cell is its two categories, in each test; several of a kind under one treatment don't exclude each other)
  r <- cbind(d[1:4, 1:2], TEST = "ALT", FROM = "N", TO = c("N", "H", "H", "H"))
  expect_error(f(r, "USUBJID", "TRTA", c("TO", "FROM"), "report R", within = "TEST"), "report R, TO by FROM: .*the first: S1")
  expect_identical(f(r[-1L, ], "USUBJID", "TRTA", c("TO", "FROM"), "report R", within = "TEST"), r[-1L, ])
  many <- rbind(r, transform(r[2L, ], TO = "N"))
  expect_identical(f(many, "USUBJID", "TRTA", "TO", "report R", within = "TEST"), many)
  # (a record of no treatment is in no column, nor in the Total)
  d$TRTA[4L] <- ""
  expect_identical(f(d, "USUBJID", "TRTA", "END", "report R"), d)
})

test_that("SR1499: one row a subject: the program has no step of a subject under several treatments", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- xo_study(withr::local_tempdir())
  f <- file.path(d, "spec", "outputs", "XO.yml")
  writeLines(c("id: XO", sub("ADPER", "ADSL", sub("TRTA\\]$", "TRT01A]", sub("^  - .*$", "  - {id: rec_sub, subjects_by: [STUDYID, USUBJID]}",
             xo_lines("t_event", c("  from: ADAE", XO_TOTAL, XO_EVENTS), "rec_sub"))))), f)
  p <- paste(suppressMessages(suppressWarnings(tfl_ard_code(tfl_read_study_spec(d), output_id = "XO", save = FALSE))), collapse = "\n")
  expect_no_match(p, "total_n_once|first_group|paste\\(USUBJID|distinct\\(")
})

test_that("SR1499 no ARD of a crossover study holds a subject's ID, in a column, an attribute or a function, nor does its file", {
  skip_on_cran()
  for (p in c("haven", "ratesci", "cardx")) skip_if_not_installed(p)
  d <- id_named(xo_study(withr::local_tempdir()))
  for (n in c("t_event total", "t_event count", "t_hierarchy count total", "t_hierarchy worst total", "t_summary total", "t_dm_baseline", "t_disposition",
              "t_shift", "t_by_visit", "t_survival", "sample_dm_rows")) {
    o <- xo_cases[[n]]
    a <- expect_ard_no_id(d, xo_lines(o$template, o$args, o$row), n)
    twice <- a[a$stat_name %in% "N_twice", ]
    expect_equal(unlist(twice$stat), 4, info = n)
    expect_identical(twice$stat_label, "Subjects in several groups", info = n)
  }
})
