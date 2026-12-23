# ============================================================================
#  Program    : programs/tfl/T-14-1-6.R
#  Output     : T-14-1-6 (table) -> output/tfl/T-14-1-6.rtf
#  Description: Demographics, race's Asian sub-categories as a block of
#               their own (screened subjects by arm, Total; ASIANSUB derived
#               for demonstration)
#  Generated  : <masked>
#  The data part makes `ard`; the report part is written from spec/.
# ============================================================================

stopifnot("run it from the study folder" = file.exists("study.yml"))
# this run of the program: the study's setup runs once in it
options(tflplanner.run = basename(tempfile("run")))
# the study's setup: its packages, data, helpers and rounding, the reports' page
source("programs/study_setup.R")

report_id <- "T-14-1-6"

# ---- data: this report's ARD -----------------------------------------------
# this report's rows of the study ARD (made by programs/ard/T-14-1-6.R)
if (!file.exists(file.path(path_ard, "report/T-14-1-6.rds"))) {
  stop("The study ARD has no rows for ", report_id, ": run programs/ard/T-14-1-6.R first.")
}
ard <- readRDS(file.path(path_ard, "report/T-14-1-6.rds")) |>
  filter(output_id == report_id) |>
  select(-c(output_id, population_id))

# ---- report ----------------------------------------------------------------
# the table, as spec/outputs/T-14-1-6.yml defines it
# BIGN: the column headings' N, apart from the table's rows
bign <- bign_values(ard, total = "Total")
ard <- bign_drop(ard)

plan <- ard |>
  normalize_ard() |>
  table_plan(cols = "ARMGRP", rows = c(group = "variable")) |>
  plan_cells(
    default = list(n == 0 ~ "0", "{n:.0f} ({p:.1f%})"),
    continuous = list(
      n = "{N:.0f}",
      "Mean (SD)" = "{mean:.1f} ({sd:.2f})",
      Median = "{median:.1f}",
      "Min, Max" = "{min:.0f}, {max:.0f}"
    ),
    na = "-"
  ) |>
  plan_total(label = "Total") |>
  plan_levels(
    variable = c("AGE", "AGEGR1", "SEX", "RACE", "ASIANSUB", "ETHNIC")
  ) |>
  plan_labels(
    variable = c(
      AGE = "Age (years)",
      AGEGR1 = "Age group, n (%)",
      SEX = "Sex, n (%)",
      RACE = "Race, n (%)",
      ASIANSUB = "Asian sub-category, n (%)",
      ETHNIC = "Ethnicity, n (%)"
    ),
    RACE = c(
      WHITE = "White",
      "BLACK OR AFRICAN AMERICAN" = "Black or African American",
      ASIAN = "Asian",
      "AMERICAN INDIAN OR ALASKA NATIVE" = "American Indian or Alaska Native",
      "NATIVE HAWAIIAN OR OTHER PACIFIC ISLANDER" = "Native Hawaiian or Other Pacific Islander",
      OTHER = "Other"
    ),
    ASIANSUB = c(
      CHINESE = "Chinese",
      JAPANESE = "Japanese",
      KOREAN = "Korean",
      OTHER = "Other"
    ),
    SEX = c(F = "Female", M = "Male"),
    AGEGR1 = c("<65" = "<65 years", ">=65" = ">=65 years"),
    ETHNIC = c(
      "HISPANIC OR LATINO" = "Hispanic or Latino",
      "NOT HISPANIC OR LATINO" = "Not Hispanic or Latino",
      "NOT REPORTED" = "Not reported",
      UNKNOWN = "Unknown"
    )
  ) |>
  plan_col_header(
    tribble(
      ~line, ~cols,       ~span,  ~text,
      "1",   "row_label", NA,     NA,
      "1",   ".values",   "each", "{col}",
      "2",   "row_label", NA,     "Characteristic",
      "2",   ".values",   "each", "(N={n})"
    ),
    values = bign
  ) |>
  plan_stub(name = "row_label", before = TRUE, heading = "") |>
  plan_blanks(
    where = "between_groups",
    first = TRUE,
    last = TRUE,
    counted = TRUE
  ) |>
  plan_paginate_rows(max_rows = 22) |>
  plan_columns(widths = c(row_label = 40, .values = 18)) |>
  plan_style(align_count_pct = TRUE)

# the report, as spec/outputs/T-14-1-6.yml defines it
doc <- rtf_document(
  page = list(
    paper_size = "letter",
    orientation = "landscape",
    margin_top_in = 0.75,
    margin_bottom_in = 0.75,
    margin_left_in = 0.75,
    margin_right_in = 0.75
  ),
  style = rtf_style(font = "Courier New"),
  program_fallback = file.path(path_programs_tfl, report_id),
  tokens = list(
    OUTPUT_LABEL = "Table 14.1.6",
    OUTPUT_TITLE = "Demographic Characteristics and the Asian Sub-categories of Race",
    OUTPUT_POPULATION = "All Screened Subjects"
  ),
  file = "output/tfl/T-14-1-6.rtf"
) |>
  rtf_section(
    header = header_page_standard,
    footer = rtf_footer(
      list(
        c(l = "Screened subjects: all subjects of ADSL, screen failures included (a column of their own).  Percentages of the column's subjects."),
        c(l = "Asian sub-categories (ASIANSUB: Chinese, Japanese, Korean, Other) are derived for demonstration from the country (China, Japan, Korea; an Asian subject of another country: Other); they are not in the source data.  As an EDC collects them, each race has its own sub-category column."),
        c(l = "Source: tflspec's oncology sample study XYZ-ONC-01 (simulated ADaM data; not real patients)."),
        c(l = "{PROGRAM}       Generated on: {DATETIME}")
      )
    )
  ) |>
  rtf_tables(plan)
dir.create(path_tfl, recursive = TRUE, showWarnings = FALSE)
generate_rtfreport(doc, file.path(path_tfl, paste0(report_id, ".rtf")), overwrite = TRUE)
record_report(report_id)

# the end of this run
options(tflplanner.run = NULL)
