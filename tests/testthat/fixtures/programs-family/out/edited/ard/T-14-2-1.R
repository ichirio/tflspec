# ============================================================================
#  Program    : programs/ard/T-14-2-1.R
#  Output     : T-14-2-1 -> output/ard/report/T-14-2-1.rds
#  Analyses   : BIGN, SYSBP (SYSBP at week 24)
#  Generated  : <masked>
# ============================================================================

stopifnot("run it from the study folder" = file.exists("study.yml"))
# this run of the program: the study's setup runs once in it
options(tflplanner.run = basename(tempfile("run")))
source("programs/study_setup.R")
# the ADaM it uses, as the study's setup reads them
adsl <- study$adam$adsl
advs <- study$adam$advs

report_id <- "T-14-2-1"

# ---- code lists: each value in its order, as it is in the ARD ----
# (a value a list does not have stops the program: add it to the list)
cl_trt01a <- c("Drug X", "Control")

# ---- data ----
adsl <- order_levels(adsl)
advs <- order_levels(advs, from = adsl)

# adsl_saf: the subjects. population SAF (Safety Analysis Set)
adsl_saf <- adsl |>
  filter(SAFFL == "Y") |>
  set_levels(TRT01A = cl_trt01a)
# advs_saf_sysbp: the records. ADVS of the subjects of adsl_saf
advs_saf_sysbp <- advs |>
  inner_join(
    select(adsl_saf, USUBJID),
    by = "USUBJID",
    relationship = "many-to-one"
  ) |>
  filter(PARAMCD == "SYSBP", AVISIT == "CYCLE 9 DAY 1") |>
  set_levels(TRT01A = cl_trt01a)

# ---- analyses ----
# BIGN
.ard_bign <- adsl_saf |>
  mutate(across(where(is.character), ~ na_if(.x, ""))) |>
  ard_or_none(
    ard_tabulate,
    variables = TRT01A,
    fmt_fun = everything() ~ fmt_default
  ) |>
  apply_fmt_fun() |>
  tag_ard(report_id, "BIGN", population = "SAF")

# SYSBP: SYSBP at week 24
.ard_sysbp <- advs_saf_sysbp |>
  ard_or_none(
    ard_summary,
    by = TRT01A,
    variables = c(BASE, AVAL, CHG),
    statistic = ~ c(
      continuous_summary_fns(c("N", "mean", "sd")),
      tfl_stats[c("se", "mean_lcl", "mean_ucl")],
      continuous_summary_fns(c("median", "min", "max"))
    ),
    fmt_fun = everything() ~ fmt_default
  ) |>
  apply_fmt_fun() |>
  tag_ard(report_id, "SYSBP", population = "SAF")

ard <- bind_items(.ard_bign, .ard_sysbp)
# the report's ARD into its own file, with the fingerprint of its
# definition (tfl_ard_spec_hash())
save_ard(ard, report_id, definition = "9f0c56747d10fa53e6274482e796ea46")

# the end of this run
options(tflplanner.run = NULL)
