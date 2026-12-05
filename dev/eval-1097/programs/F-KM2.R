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
content <- km_plot(
    fit = fit,
    type = "survival",
    time_unit = "months",
    censor_mark = TRUE,
    median_line = FALSE,
    conf_band = "none",
    x_breaks = c(0, 6, 12, 18, 24),
    legend_position = "bottom",
    legend_inside = "top_right",
    risktable = TRUE,
    risktable_stats = "n.risk",
    risktable_labels = c(n.risk = "Number at Risk"),
    linewidth = 0.3,
    censor_shape = 3,
    censor_size = 3,
    risk_text_size = 3.5
  )
