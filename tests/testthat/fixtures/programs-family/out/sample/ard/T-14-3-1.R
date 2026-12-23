# ============================================================================
#  Program    : programs/ard/T-14-3-1.R
#  Output     : T-14-3-1 -> output/ard/report/T-14-3-1.rds
#  Analyses   : BIGN (Subjects per group), TEAE (TEAE by SOC / PT)
#  Generated  : <masked>
# ============================================================================

stopifnot("run it from the study folder" = file.exists("study.yml"))
# this run of the program: the study's setup runs once in it
options(tflplanner.run = basename(tempfile("run")))
source("programs/study_setup.R")
# the ADaM it uses, as the study's setup reads them
adsl <- study$adam$adsl
adae <- study$adam$adae

report_id <- "T-14-3-1"

# ---- code lists: each value in its order, as it is in the ARD ----
# (a value a list does not have stops the program: add it to the list)
cl_trt01a <- c("Drug X", "Control")

# ---- data ----
adsl <- order_levels(adsl, c("AEBODSYS", "AEDECOD"))
adae <- order_levels(adae, c("AEBODSYS", "AEDECOD"), from = adsl)

# adsl_saf: the subjects. population SAF (Safety Analysis Set)
adsl_saf <- adsl |>
  filter(SAFFL == "Y") |>
  set_levels(TRT01A = cl_trt01a)
# adae_saf: the records. ADAE of the subjects of adsl_saf, TRT01A from ADSL
adae_saf <- adae |>
  select(-any_of("TRT01A")) |>
  inner_join(
    select(adsl_saf, USUBJID, TRT01A),
    by = "USUBJID",
    relationship = "many-to-one"
  ) |>
  filter(TRTEMFL == "Y") |>
  set_levels(TRT01A = cl_trt01a)

# ---- analyses ----
# BIGN: Subjects per group
.ard_bign <- adsl_saf |>
  mutate(across(where(is.character), ~ na_if(.x, ""))) |>
  ard_or_none(
    ard_tabulate,
    variables = TRT01A,
    fmt_fun = everything() ~ fmt_default
  ) |>
  apply_fmt_fun() |>
  tag_ard(report_id, "BIGN", population = "SAF")

# TEAE: TEAE by SOC / PT
.ard_teae <- adae_saf |>
  ard_hierarchical_or_none(
    by = TRT01A,
    variables = c(AEBODSYS, AEDECOD),
    denominator = adsl_saf,
    id = USUBJID,
    over_variables = TRUE
  ) |>
  fmt_ard(fmt_default) |>
  tag_ard(report_id, "TEAE", population = "SAF")

ard <- bind_items(.ard_bign, .ard_teae)
# the report's ARD into its own file, with the fingerprint of its
# definition (tfl_ard_spec_hash())
save_ard(ard, report_id, definition = "fea822c2d068b2ba9dddcdaa547e42f7")

# the end of this run
options(tflplanner.run = NULL)
