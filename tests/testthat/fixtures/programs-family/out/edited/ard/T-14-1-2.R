# ============================================================================
#  Program    : programs/ard/T-14-1-2.R
#  Output     : T-14-1-2 -> output/ard/report/T-14-1-2.rds
#  Analyses   : BIGN, DISP (Status at end of study)
#  Generated  : <masked>
# ============================================================================

stopifnot("run it from the study folder" = file.exists("study.yml"))
# this run of the program: the study's setup runs once in it
options(tflplanner.run = basename(tempfile("run")))
source("programs/study_setup.R")
# the ADaM it uses, as the study's setup reads them
adsl <- study$adam$adsl

report_id <- "T-14-1-2"

# ---- code lists: each value in its order, as it is in the ARD ----
# (a value a list does not have stops the program: add it to the list)
cl_trt01a <- c("Drug X", "Control")
cl_eosstt <- c("ONGOING", "DISCONTINUED")

# ---- data ----
adsl <- order_levels(adsl)

# adsl_saf: the subjects. population SAF (Safety Analysis Set)
adsl_saf <- adsl |>
  filter(SAFFL == "Y") |>
  set_levels(TRT01A = cl_trt01a, EOSSTT = cl_eosstt)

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

# DISP: Status at end of study
.ard_disp <- adsl_saf |>
  mutate(across(where(is.character), ~ na_if(.x, ""))) |>
  ard_or_none(
    ard_tabulate,
    by = TRT01A,
    variables = EOSSTT,
    statistic = ~ c("n", "p"),
    fmt_fun = everything() ~ fmt_default
  ) |>
  apply_fmt_fun() |>
  tag_ard(report_id, "DISP", population = "SAF")

ard <- bind_items(.ard_bign, .ard_disp)
# the report's ARD into its own file, with the fingerprint of its
# definition (tfl_ard_spec_hash())
save_ard(ard, report_id, definition = "1ca1919c80945c07f2acd60a20d0d2b9")

# the end of this run
options(tflplanner.run = NULL)
