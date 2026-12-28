# T-DM-1: Demographics: form 1, cards

# ==== the analyses (the ARD) ====
# ---- analyses ----
# BIGN: Subjects per group
.ard_bign <- adsl_sub |>
  mutate(across(where(is.character), ~ na_if(.x, ""))) |>
  ard_or_none(ard_tabulate, variables = TRT01A) |>
  fmt_ard(
    modifyList(
      fmt_default,
      list(
        N = 0L,
        mean = 2L,
        sd = 3L,
        median = 1L,
        min = 0L,
        max = 0L,
        p = label_round(1, scale = 100),
        `AGE:mean` = 1L,
        `AGE:sd` = 2L
      )
    )
  ) |>
  tag_ard(report_id, "BIGN", population = "SAF")

# AGE: Continuous
.ard_age <- adsl_sub |>
  ard_or_none(
    ard_summary,
    by = TRT01A,
    variables = AGE,
    statistic = ~ continuous_summary_fns(
      c("N", "mean", "sd", "median", "min", "max")
    ),
    fmt_fun = everything() ~ modifyList(
      fmt_default,
      list(
        N = 0L,
        mean = 1L,
        sd = 2L,
        median = 1L,
        min = 0L,
        max = 0L,
        p = label_round(1, scale = 100)
      )
    )
  ) |>
  apply_fmt_fun() |>
  tag_ard(report_id, "AGE", population = "SAF")

.ard_agegr1_data <- mutate(adsl_sub, AGEGR1 = missing_level(AGEGR1, "Missing", in_group(TRT01A)))
# AGEGR1: Categorical
.ard_agegr1 <- .ard_agegr1_data |>
  mutate(
    across(where(is.character), ~ na_if(.x, "")),
    across(
      any_of("AGEGR1") & where(is.factor),
      ~ drop_unused_levels(.x, "Missing")
    )
  ) |>
  ard_or_none(
    ard_tabulate,
    by = TRT01A,
    variables = AGEGR1,
    denominator = adsl_sub,
    statistic = ~ c("n", "N", "p")
  ) |>
  fmt_ard(
    modifyList(
      fmt_default,
      list(
        N = 0L,
        mean = 2L,
        sd = 3L,
        median = 1L,
        min = 0L,
        max = 0L,
        p = label_round(1, scale = 100),
        `AGE:mean` = 1L,
        `AGE:sd` = 2L
      )
    )
  ) |>
  tag_ard(report_id, "AGEGR1", population = "SAF")

.ard_sex_data <- mutate(adsl_sub, SEX = missing_level(SEX, "Missing", in_group(TRT01A)))
# SEX: Categorical
.ard_sex <- .ard_sex_data |>
  mutate(
    across(where(is.character), ~ na_if(.x, "")),
    across(
      any_of("SEX") & where(is.factor),
      ~ drop_unused_levels(.x, "Missing")
    )
  ) |>
  ard_or_none(
    ard_tabulate,
    by = TRT01A,
    variables = SEX,
    denominator = adsl_sub,
    statistic = ~ c("n", "N", "p")
  ) |>
  fmt_ard(
    modifyList(
      fmt_default,
      list(
        N = 0L,
        mean = 2L,
        sd = 3L,
        median = 1L,
        min = 0L,
        max = 0L,
        p = label_round(1, scale = 100),
        `AGE:mean` = 1L,
        `AGE:sd` = 2L
      )
    )
  ) |>
  tag_ard(report_id, "SEX", population = "SAF")

.ard_race_data <- mutate(adsl_sub, RACE = missing_level(RACE, "Missing", in_group(TRT01A)))
# RACE: Categorical
.ard_race <- .ard_race_data |>
  mutate(
    across(where(is.character), ~ na_if(.x, "")),
    across(
      any_of("RACE") & where(is.factor),
      ~ drop_unused_levels(.x, "Missing")
    )
  ) |>
  ard_or_none(
    ard_tabulate,
    by = TRT01A,
    variables = RACE,
    denominator = adsl_sub,
    statistic = ~ c("n", "N", "p")
  ) |>
  fmt_ard(
    modifyList(
      fmt_default,
      list(
        N = 0L,
        mean = 2L,
        sd = 3L,
        median = 1L,
        min = 0L,
        max = 0L,
        p = label_round(1, scale = 100),
        `AGE:mean` = 1L,
        `AGE:sd` = 2L
      )
    )
  ) |>
  tag_ard(report_id, "RACE", population = "SAF")

ard <- bind_items(.ard_bign, .ard_age, .ard_agegr1, .ard_sex, .ard_race)


# ==== the content (the table's plan) ====
# BIGN: the column headings' N, apart from the table's rows
bign <- bign_values(ard)
ard <- bign_drop(ard)

plan <- ard |>
  normalize_ard() |>
  table_plan(cols = "TRT01A", rows = c(group = "variable")) |>
  # (template t_summary)
  plan_cells(
    categorical = list(n == 0 ~ "0", "{n} ({p:.1f%})"),
    continuous = list(
      n = "{N}",
      "Mean (SD)" = "{mean} ({sd})",
      Median = "{median}",
      "Min, Max" = "{min}, {max}"
    ),
    na = "-"
  ) |>
  # (template t_summary)
  plan_empty(
    text = "No observations meet the reporting criteria.",
    when = records_none(ard),
    position = "replace"
  ) |>
  # (template t_summary)
  plan_col_header(
    data.frame(
      line = c("1", "1", "2", "2"),
      cols = c("row_label", ".values", "row_label", ".values"),
      span = c(NA, "each", NA, "each"),
      text = c(NA, "{col}", "Characteristic", "(N={n})")
    ),
    values = bign
  ) |>
  # (study default)
  plan_stub(name = "row_label", heading = "", before = TRUE) |>
  # (study default)
  plan_blanks(
    where = "between_groups",
    first = TRUE,
    last = TRUE,
    counted = TRUE
  ) |>
  # (template t_summary)
  plan_paginate_rows(
    max_rows = 26,
    min_group_rows = 2,
    cont_label = " (Cont.)",
    split = "group_safe"
  ) |>
  # (study default)
  plan_columns(widths = c(row_label = 40, .values = 18)) |>
  # (study default)
  plan_style(align_count_pct = TRUE)
