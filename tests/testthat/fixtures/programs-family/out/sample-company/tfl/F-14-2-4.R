# ============================================================================
#  Program    : programs/tfl/F-14-2-4.R
#  Output     : F-14-2-4 (figure) -> output/tfl/F-14-2-4.rtf
#  Description: Hazard ratio of the time to first skin disorder by subgroup
#               (forest plot)
#  Generated  : <masked>
#  The data and content parts make `content` (the report's cards); the report part is written from spec/.
#  Edit its `content:` in spec/outputs/F-14-2-4.yml, not this code.
# ============================================================================

stopifnot("run it from the study folder" = file.exists("study.yml"))
# this run of the program: the study's setup runs once in it
options(tflplanner.run = basename(tempfile("run")))
# the study's setup: its packages, data, helpers and rounding, the reports' page
source("programs/study_setup.R")
# the ADaM it uses, as the study's setup reads them
adsl <- study$adam$adsl
adtte <- study$adam$adtte
# the figure style of the company standards, the figures' packages, and the figure checks
source("programs/tfl/fig_setup.R")

report_id <- "F-14-2-4"

# the report's analysis data (its ARD definition)
# ---- data ----
adsl <- order_levels(adsl)
adtte <- order_levels(adtte, from = adsl)

# adsl_sub: the subjects. population SAF (Safety Analysis Set)
adsl_sub <- filter(adsl, SAFFL == "Y")
# adtte_sub: the records. ADTTE of the subjects of adsl_sub, TRT01A, SEX,
# AGEGR1 from ADSL
adtte_sub <- adtte |>
  select(-any_of(c("TRT01A", "SEX", "AGEGR1"))) |>
  inner_join(
    select(adsl_sub, USUBJID, TRT01A, SEX, AGEGR1),
    by = "USUBJID",
    relationship = "many-to-one"
  ) |>
  filter(PARAMCD == "TTSKIN") |>
  tfl_check_ref("TRT01A", "Control", arg = "ref_group") |>
  (function(d, g = setdiff(levels(droplevels(as.factor(d[["TRT01A"]]))), "Control")) if (length(g) > 1L) stop("Write the group compared with the control group in `compare`: the groups of TRT01A in the data are ", paste(c("Control", g), collapse = ", "), ".", call. = FALSE) else d[d[["TRT01A"]] %in% c("Control", g), , drop = FALSE])() |>
  mutate(
    TRT01A = if (length(TRT01A)) relevel(droplevels(as.factor(TRT01A)), ref = "Control") else droplevels(as.factor(TRT01A))
  )

# this figure's ARD (its own file, made by programs/ard/F-14-2-4.R)
ard <- read_ard("F-14-2-4")
# (the definition it was made from: the report records it)
ard_built <- ard_fingerprint("F-14-2-4")

# the figure content forest_hr()
content <- forest_hr(
  ard = ard,
  params = list(
    compare_layout = "colours",
    overall_label = "All subjects",
    x_label = "Hazard Ratio (95% CI), Drug X vs Control",
    size_by_n = FALSE,
    bold_headings = FALSE,
    n_text = TRUE,
    hr_cell = "{estimate:.2f} ({conf.low:.2f}, {conf.high:.2f})",
    conf_level = 0.95,
    axis_title_width = 50
  )
)

# ---- report ----------------------------------------------------------------
# the report, as spec/outputs/F-14-2-4.yml defines it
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
    OUTPUT_LABEL = "Figure 14.2.4",
    OUTPUT_TITLE = "Hazard Ratio of Time to First Treatment-Emergent Skin Disorder by Subgroup",
    OUTPUT_POPULATION = "Safety Analysis Set"
  ),
  file = "output/tfl/F-14-2-4.rtf"
) |>
  rtf_section(header = header_page_standard, footer = footer_page_standard) |>
  rtf_figures(content)
generate_rtfreport(doc, file.path(path_tfl, paste0(report_id, ".rtf")), overwrite = TRUE)
record_report(report_id, ard = ard_built)

# the end of this run
options(tflplanner.run = NULL)
