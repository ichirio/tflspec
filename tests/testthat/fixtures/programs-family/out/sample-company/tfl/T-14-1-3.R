# ============================================================================
#  Program    : programs/tfl/T-14-1-3.R
#  Output     : T-14-1-3 (table) -> output/tfl/T-14-1-3.rtf
#  Description: Age group and sex: the ARD keeps cards' default n, N and p;
#               the table prints n (%) and leaves the N rows out
#  Generated  : <masked>
#  The data part makes `data`; the report part is written from spec/.
# ============================================================================

stopifnot("run it from the study folder" = file.exists("study.yml"))
# this run of the program: the study's setup runs once in it
options(tflplanner.run = basename(tempfile("run")))
# the study's setup: its packages, data, helpers and rounding, the reports' page
source("programs/study_setup.R")

report_id <- "T-14-1-3"

# ---- data: this report's normalized ARD ------------------------------------
# Example Pharma: this report's rows of output/ard/report/T-14-1-3.rds for T-14-1-3 (programs/tfl/T-14-1-3.R)
# this report's rows of the study ARD (made by programs/ard/T-14-1-3.R)
if (!file.exists(file.path(path_ard, "report/T-14-1-3.rds"))) {
  stop("The study ARD has no rows for ", report_id, ": run programs/ard/T-14-1-3.R first.")
}
ard <- readRDS(file.path(path_ard, "report/T-14-1-3.rds")) |>
  filter(output_id == report_id) |>
  select(-c(output_id, population_id))

data <- normalize_ard(ard)
# Example Pharma: the company's normalization
data <- data[!is.na(data$stat), , drop = FALSE]

# ---- report ----------------------------------------------------------------
# the table, as spec/outputs/T-14-1-3.yml defines it
# BIGN: the column headings' N, apart from the table's rows
bign <- bign_values(data)
data <- bign_drop(data)

# the code lists: each code in its order (its label, when it has one)
cl_trt01a <- c("Drug X", "Control")
cl_sex <- c(F = "Female", M = "Male")
cl_agegr1 <- c("<65" = "<65 years", ">=65" = ">=65 years")

plan <- table_plan(data, cols = "TRT01A", rows = c(group = "variable")) |>
  plan_cells(default = list(n == 0 ~ "0", "{n:.0f} ({p:.1f%})"), na = "-") |>
  plan_levels(
    TRT01A = cl_trt01a,
    SEX = names(cl_sex),
    AGEGR1 = names(cl_agegr1)
  ) |>
  plan_labels(
    variable = c(AGEGR1 = "Age group, n (%)", SEX = "Sex, n (%)"),
    SEX = c(F = "Female", M = "Male"),
    AGEGR1 = c("<65" = "<65 years", ">=65" = ">=65 years")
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
  plan_paginate_rows(max_rows = 26) |>
  plan_columns(widths = c(row_label = 40, .values = 18)) |>
  plan_style(align_count_pct = TRUE)

# the report, as spec/outputs/T-14-1-3.yml defines it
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
    OUTPUT_LABEL = "Table 14.1.3",
    OUTPUT_TITLE = "Age Group and Sex",
    OUTPUT_POPULATION = "Safety Analysis Set"
  ),
  file = "output/tfl/T-14-1-3.rtf"
) |>
  rtf_section(header = header_page_standard, footer = footer_page_standard) |>
  rtf_tables(plan)
dir.create(path_tfl, recursive = TRUE, showWarnings = FALSE)
generate_rtfreport(doc, file.path(path_tfl, paste0(report_id, ".rtf")), overwrite = TRUE)
record_report(report_id)

# the end of this run
options(tflplanner.run = NULL)
