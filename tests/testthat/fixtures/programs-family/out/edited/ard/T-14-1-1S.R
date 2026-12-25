# ============================================================================
#  Program    : programs/ard/T-14-1-1S.R
#  Output     : T-14-1-1S -> output/ard/report/T-14-1-1S.rds
#  Analyses   : BIGN (Subjects per group), DEMOG (Demographics, run
#               together), CONT (Continuous), CAT (Categorical)
#  Generated  : <masked>
# ============================================================================

stopifnot("run it from the study folder" = file.exists("study.yml"))
# this run of the program: the study's setup runs once in it
options(tflplanner.run = basename(tempfile("run")))
source("programs/study_setup.R")
# the ADaM it uses, as the study's setup reads them
adsl <- study$adam$adsl

report_id <- "T-14-1-1S"

# ---- code lists: each value in its order, as it is in the ARD ----
# (a value a list does not have stops the program: add it to the list)
cl_trt01a <- c("Drug X", "Control")
cl_sex <- c("F", "M")
cl_agegr1 <- c("<65", ">=65")
cl_race <- c(
  "WHITE",
  "BLACK OR AFRICAN AMERICAN",
  "ASIAN",
  "AMERICAN INDIAN OR ALASKA NATIVE",
  "NATIVE HAWAIIAN OR OTHER PACIFIC ISLANDER",
  "OTHER"
)
cl_ethnic <- c(
  "HISPANIC OR LATINO",
  "NOT HISPANIC OR LATINO",
  "NOT REPORTED",
  "UNKNOWN"
)

# ---- data ----
adsl <- order_levels(adsl)

# adsl_saf: the subjects. population SAF (Safety Analysis Set)
adsl_saf <- adsl |>
  filter(SAFFL == "Y") |>
  set_levels(
    TRT01A = cl_trt01a,
    SEX = cl_sex,
    AGEGR1 = cl_agegr1,
    RACE = cl_race,
    ETHNIC = cl_ethnic
  )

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

# DEMOG: Demographics, run together (runs CONT, CAT)
.ard_demog <- adsl_saf |>
  ard_stack(
    .by = TRT01A,
    ard_summary(
      variables = AGE,
      statistic = ~ continuous_summary_fns(
        c("N", "mean", "sd", "median", "min", "max")
      ),
      fmt_fun = everything() ~ fmt_default
    ),
    ard_tabulate(
      variables = c(AGEGR1, SEX, RACE, ETHNIC),
      statistic = ~ c("n", "p"),
      fmt_fun = everything() ~ fmt_default
    ),
    .by_stats = FALSE
  ) |>
  fmt_ard(fmt_default, skip = c("AGE", "AGEGR1", "SEX", "RACE", "ETHNIC")) |>
  tag_ard(
    report_id,
    "DEMOG",
    population = "SAF",
    analyses = list(CONT = "AGE", CAT = c("AGEGR1", "SEX", "RACE", "ETHNIC"))
  )

ard <- bind_items(.ard_bign, .ard_demog)
# the report's ARD into its own file, with the fingerprint of its
# definition (tfl_ard_spec_hash())
save_ard(ard, report_id, definition = "a437f5bf789937bf3fa66d4d86087223")

# the end of this run
options(tflplanner.run = NULL)
