# ==== report program: its content ====
# ---- data ------------------------------------------------------------------
adtte_sub <- adtte |>
  order_levels() |>
  inner_join(
    select(adsl_sub, USUBJID),
    by = "USUBJID",
    relationship = "many-to-one"
  ) |>
  filter(PARAMCD == "OS") |>
  tte_time("months")

fit <- survfit2(Surv(AVAL, CNSR == 0) ~ TRT01P, data = adtte_sub)

# ---- plot ------------------------------------------------------------------
content <- ggsurvfit(x = fit, type = "survival", linewidth = 0.3) +
  add_censor_mark(shape = 3, size = 3, stroke = 0.6) +
  scale_colour_tfl(palette = "treatment") +
  scale_fill_tfl(palette = "treatment") +
  scale_x_continuous(breaks = c(0, 6, 12, 18, 24)) +
  scale_y_continuous(breaks = seq(0, 1, by = 0.2)) +
  coord_cartesian(ylim = c(0, 1)) +
  labs(x = "Time (Months)", y = "Survival Probability") +
  theme_tfl() +
  theme(legend.position = "bottom", legend.title = element_blank()) +
  add_risktable(
    risktable_stats = "n.risk",
    stats_label = list(n.risk = "Number at Risk"),
    times = c(0, 6, 12, 18, 24),
    size = 3.5
  )
