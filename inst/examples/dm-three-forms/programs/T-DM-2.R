# T-DM-2: Demographics: form 2, an analysis function and content cards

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

# DM: Demographics
.ard_dm <- adsl_sub |>
  sample_dm_ard_rows(
    by = TRT01A,
    denominator = adsl_sub,
    overall = FALSE,
    defs = list(list(analysis_id = "AGE", variable = "AGE", type = "continuous", statistics = "N|mean|sd|median|min|max"), list(analysis_id = "AGEGR1", variable = "AGEGR1", type = "categorical"), list(analysis_id = "SEX", variable = "SEX", type = "categorical"), list(analysis_id = "RACE", variable = "RACE", type = "categorical")),
    missing = TRUE,
    missing_text = "Missing"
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
  tag_ard(report_id, "DM", population = "SAF")

ard <- bind_items(.ard_bign, .ard_dm)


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
