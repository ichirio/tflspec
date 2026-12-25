# ============================================================================
#  Program    : programs/tfl/F-14-2-3.R
#  Output     : F-14-2-3 (figure) -> output/tfl/F-14-2-3.rtf
#  Description: KM curves of the time to first skin disorder
#  Generated  : <masked>
#  The data and content parts make `content` (the report's cards); the report part is written from spec/.
#  Edit its `content:` in spec/outputs/F-14-2-3.yml, not this code.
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

report_id <- "F-14-2-3"

# the report's analysis data (its ARD definition)
# ---- data ----
adsl <- order_levels(adsl)
adtte <- order_levels(adtte, from = adsl)

# adsl_sub: the subjects. population SAF (Safety Analysis Set)
adsl_sub <- filter(adsl, SAFFL == "Y")
# adtte_sub: the records. ADTTE of the subjects of adsl_sub, TRT01A from ADSL
adtte_sub <- adtte |>
  select(-any_of("TRT01A")) |>
  inner_join(
    select(adsl_sub, USUBJID, TRT01A),
    by = "USUBJID",
    relationship = "many-to-one"
  ) |>
  filter(PARAMCD == "TTSKIN") |>
  tte_time("days")

# km_fit: a model, kept as km_fit (not in the ARD)
km_fit <- survfit2(Surv(AVAL, CNSR == 0) ~ TRT01A, data = adtte_sub, conf.type = "log-log", conf.int = 0.95)

# ---- data ------------------------------------------------------------------
# ---- plot ------------------------------------------------------------------
content <- ggsurvfit(
    x = km_fit,
    type = "survival",
    linewidth = tfl_num("line_width", "km")
  ) +
  add_censor_mark(
    shape = tfl_setting("censor_shape", "km"),
    size = tfl_num("censor_size", "km"),
    stroke = tfl_num("censor_stroke", "km"),
    show.legend = FALSE
  ) +
  scale_colour_tfl(palette = "treatment", labels = tfl_code_labels("TRT01A")) +
  scale_fill_tfl(palette = "treatment", labels = tfl_code_labels("TRT01A")) +
  scale_x_continuous(
    breaks = time_breaks("days", max(km_fit$time), NULL, NULL),
    limits = function(x, b = time_breaks("days", max(km_fit$time), NULL, NULL)) range(x, b[b <= x[2] + 0.05 * diff(x)], na.rm = TRUE)
  ) +
  scale_y_continuous(breaks = seq(0, 1, by = tfl_num("y_by", "km"))) +
  coord_cartesian(ylim = c(0, 1)) +
  labs(x = "Time (Days)", y = "Probability of No Skin Disorder") +
  theme_tfl() +
  theme(legend.position = "bottom") +
  theme(
    legend.key.width = grid::unit(30 * tfl_num("line_width", "km") * ggplot2::.pt/96, "in"),
    legend.margin = ggplot2::margin(t = 2, b = 2),
    legend.box.margin = ggplot2::margin(b = 12)
  ) +
  add_risktable(
    risktable_stats = "{ifelse(n.risk == 0 & n.event == 0 & n.censor == 0, '', n.risk)}",
    stats_label = "Number of Patients at Risk",
    size = tfl_num("risk_text_size", "km"),
    theme = list(theme_risktable_default(), scale_y_discrete(labels = tfl_code_labels("TRT01A")))
  )

# ---- report ----------------------------------------------------------------
# the report, as spec/outputs/F-14-2-3.yml defines it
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
    OUTPUT_LABEL = "Figure 14.2.3",
    OUTPUT_TITLE = "Kaplan-Meier Curves of Time to First Treatment-Emergent Skin Disorder",
    OUTPUT_POPULATION = "Safety Analysis Set"
  ),
  file = "output/tfl/F-14-2-3.rtf"
) |>
  rtf_section(header = header_page_standard, footer = footer_page_standard) |>
  rtf_figures(
    rtfplot(content, render_width = 6.5, render_height = 4.5, render_dpi = 300)
  )
generate_rtfreport(doc, file.path(path_tfl, paste0(report_id, ".rtf")), overwrite = TRUE)
record_report(report_id)

# the end of this run
options(tflplanner.run = NULL)
