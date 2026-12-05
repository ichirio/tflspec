# ==== ARD program: its analyses ====
# ---- analyses ----
# BIGN: Subjects per group
.ard_bign <- adsl_sub |>
  mutate(across(where(is.character), ~ na_if(.x, ""))) |>
  ard_tabulate(variables = TRT01A) |>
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
  dm_ard(
    by = TRT01A,
    denominator = adsl_sub,
    continuous = "AGE",
    categorical = c("AGEGR1", "SEX", "RACE"),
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


# ==== report program: its content ====
# BIGN: the column headings' N, apart from the table's rows
ard <- bign_drop(ard)

plan <- ard |>
  normalize_ard() |>
  dm_table(
    by = "TRT01A",
    cells = list(
      n = "{N}",
      "Mean (SD)" = "{mean} ({sd})",
      Median = "{median}",
      "Min, Max" = "{min}, {max}"
    ),
    max_rows = 30
  ) |>
  # (study default)
  plan_cells(categorical = list(n == 0 ~ "0", "{n} ({p:.1f%})"), na = "-") |>
  # (study default)
  plan_stub(name = "row_label", heading = "", before = TRUE) |>
  # (study default)
  plan_blanks(where = "between_groups")
