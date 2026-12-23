# ============================================================================
#  Program    : programs/tfl/T-14-2-1.R
#  Output     : T-14-2-1 (table) -> output/tfl/T-14-2-1.rtf
#  Description: Systolic blood pressure: change from baseline at week 24
#               (cycle 9 day 1)
#  Generated  : <masked>
#  The data part makes `ard`; the report part is written from spec/.
# ============================================================================

stopifnot("run it from the study folder" = file.exists("study.yml"))
# this run of the program: the study's setup runs once in it
options(tflplanner.run = basename(tempfile("run")))
# the study's setup: its packages, data, helpers and rounding, the reports' page
source("programs/study_setup.R")

report_id <- "T-14-2-1"

# ---- data: this report's ARD -----------------------------------------------
# this report's rows of the study ARD (made by programs/ard/T-14-2-1.R)
if (!file.exists(file.path(path_ard, "report/T-14-2-1.rds"))) {
  stop("The study ARD has no rows for ", report_id, ": run programs/ard/T-14-2-1.R first.")
}
ard <- readRDS(file.path(path_ard, "report/T-14-2-1.rds")) |>
  filter(output_id == report_id) |>
  select(-c(output_id, population_id))

# ---- report ----------------------------------------------------------------
# the table, as spec/outputs/T-14-2-1.yml defines it
# BIGN: the column headings' N, apart from the table's rows
bign <- bign_values(ard)
ard <- bign_drop(ard)

plan <- ard |>
  normalize_ard() |>
  table_plan(cols = "TRT01A", rows = c(group = "variable")) |>
  plan_cells(
    default = list(n == 0 ~ "0", "{n:.0f} ({p:.1f%})"),
    continuous = list(
      n = "{N:.0f}",
      "Mean (SD)" = "{mean:.1f} ({sd:.2f})",
      SE = "{se:.2f}",
      "95% CI of the mean" = "{mean_lcl:.1f}, {mean_ucl:.1f}",
      Median = "{median:.1f}",
      "Min, Max" = "{min:.0f}, {max:.0f}"
    ),
    na = "-"
  ) |>
  plan_labels(
    variable = c(
      BASE = "Baseline (mmHg)",
      AVAL = "Week 24, cycle 9 day 1 (mmHg)",
      CHG = "Change from baseline (mmHg)"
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
  plan_paginate_rows(max_rows = 26, split = "group_safe") |>
  plan_columns(widths = c(row_label = 40, .values = 18)) |>
  plan_style(align_count_pct = TRUE)

# the report, as spec/outputs/T-14-2-1.yml defines it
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
    OUTPUT_LABEL = "Table 14.2.1",
    OUTPUT_TITLE = "Systolic Blood Pressure (mmHg): Change from Baseline at Week 24 (Cycle 9 Day 1)",
    OUTPUT_POPULATION = "Safety Analysis Set"
  ),
  file = "output/tfl/T-14-2-1.rtf"
) |>
  rtf_section(
    header = header_page_standard,
    footer = rtf_footer(
      list(
        c(l = "SD = Standard Deviation; SE = Standard Error; CI = Confidence Interval (t distribution)."),
        c(l = "Systolic blood pressure on day 1 of each 21-day cycle; week 24 is cycle 9 day 1."),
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
