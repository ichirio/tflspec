# ============================================================================
#  Program    : programs/ard/F-14-2-4.R
#  Output     : F-14-2-4 -> output/ard/report/F-14-2-4.rds
#  Analyses   : BIGN (Subjects per group), HR (Hazard ratio, overall and in
#               each subgroup level)
#  Generated  : <masked>
# ============================================================================

stopifnot("run it from the study folder" = file.exists("study.yml"))
# this run of the program: the study's setup runs once in it
options(tflplanner.run = basename(tempfile("run")))
source("programs/study_setup.R")
# the ADaM it uses, as the study's setup reads them
adsl <- study$adam$adsl
adtte <- study$adam$adtte

report_id <- "F-14-2-4"

# ---- code lists: each value in its order, as it is in the ARD ----
# (a value a list does not have stops the program: add it to the list)
cl_trt01a <- c("Control", "Drug X")

# ---- data ----
adsl <- order_levels(adsl)
adtte <- order_levels(adtte, from = adsl)

# adsl_sub: the subjects. population SAF (Safety Analysis Set)
adsl_sub <- adsl |>
  filter(SAFFL == "Y") |>
  set_levels(TRT01A = cl_trt01a)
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

# HR: in each condition row (subgroup, subgroup_lvl, where)
.ard_hr_conditions <- tribble(
  ~subgroup, ~subgroup_lvl, ~where,
  "ALL", "ALL", quote(TRUE)
)
.ard_hr_one <- function(subgroup, subgroup_lvl, where) {
  data <- adtte_sub |>
    filter(!!where)
  # HR: Hazard ratio, overall and in each subgroup level
  ard <- data |>
    ard_regression_checked(.row = c(subgroup = subgroup, subgroup_lvl = subgroup_lvl), .all = adtte_sub, 
      formula = survival::Surv(AVAL, CNSR == 0) ~ TRT01A,
      method = "coxph",
      package = "survival",
      exponentiate = TRUE,
      conf.level = 0.95
    ) |>
    mutate(group1 = "subgroup", group1_level = list(subgroup), group2 = "subgroup_lvl", group2_level = list(subgroup_lvl)) |>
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
    relevel_ard(TRT01A = cl_trt01a) |>
    tag_ard(report_id, "HR", population = "SAF")
  ard
}
.ard_hr <- purrr::pmap(.ard_hr_conditions, .ard_hr_one) |>
  bind_rows()

ard <- bind_items(.ard_bign, .ard_hr)
# the report's ARD into its own file, with the fingerprint of its
# definition (tfl_ard_spec_hash())
save_ard(ard, report_id, definition = "bc0c3b55acd98afa3f0ebdabef97780f")

# the end of this run
options(tflplanner.run = NULL)
