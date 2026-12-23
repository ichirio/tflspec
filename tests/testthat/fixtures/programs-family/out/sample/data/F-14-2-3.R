# the figure style of the company standards, the figures' packages, and the figure checks
source("programs/tfl/fig_setup.R")

# the report's analysis data (its ARD definition)
# ---- input data ----
adsl <- readRDS("data/adam/adsl.rds") |>
  blank_as_na() |>
  order_levels()
adtte <- readRDS("data/adam/adtte.rds") |>
  blank_as_na() |>
  order_levels(from = adsl)

# ---- data ----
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
