# ============================================================================
#  Program    : programs/tfl/F-14-2-4.R
#  Output     : F-14-2-4 (figure) -> output/tfl/F-14-2-4.rtf
#  Description: Hazard ratio of the time to first skin disorder by subgroup
#               (forest plot, its own ARD)
#  Generated  : <masked>
#  The data and content parts make `content` (the report's cards); the report part is written from spec/.
#  Edit its `content:` in spec/outputs/F-14-2-4.yml, not this code.
# ============================================================================

stopifnot("run it from the study folder" = file.exists("study.yml"))
# this run of the program: the study's setup runs once in it
options(tflplanner.run = basename(tempfile("run")))
# the study's setup: its packages, data, helpers and rounding, the reports' page
source("programs/study_setup.R")
# the ADaM it uses, as the study's setup reads them
adsl <- study$adam$adsl
adtte <- study$adam$adtte
# the figure style of the company standards, the figures' packages, and the figure checks
source("programs/tfl/fig_setup.R")

report_id <- "F-14-2-4"

# the data: ADTTE, ADSL (data catalog)

# the report's analysis data (its ARD definition)
# ---- data ----
adsl <- order_levels(adsl)
adtte <- order_levels(adtte, from = adsl)

# adsl_sub: the subjects. population SAF (Safety Analysis Set)
adsl_sub <- filter(adsl, SAFFL == "Y")

# adtte_saf_ttskin: the records. ADTTE of the subjects of adsl_sub, SEX, AGEGR1
# from ADSL
adtte_saf_ttskin <- adtte |>
  select(-any_of(c("SEX", "AGEGR1"))) |>
  inner_join(
    select(adsl_sub, USUBJID, SEX, AGEGR1),
    by = "USUBJID",
    relationship = "many-to-one"
  ) |>
  filter(PARAMCD == "TTSKIN")
# adsl_saf: the subjects. population SAF (Safety Analysis Set)
adsl_saf <- adsl_sub

# this figure's ARD (its own file, made by programs/ard/F-14-2-4.R)
ard <- read_ard("F-14-2-4")
# (the definition it was made from: the report records it)
ard_built <- ard_fingerprint("F-14-2-4")

# the figure's key does not hold:
stop("tfl_write_output(): F-14-2-4: a key it does not take:\n  - `plot`: a figure report's `plot:`, `plots:` and `compose:` (a figure designer's settings) is no longer read: write the figure's settings as its content's cards after its first card (`- labs: {...}`, `- theme: {...}`, `- scale_colour_manual: {...}`).\n  a figure report takes `spec_version`, `id`, `kind`, `label`, `template`, `codelists`, `data`, `analysis`, `content`, `tokens`, `page`, `figure`, `ggplot2_version`, `note`, `ai`.")

# ---- report ----------------------------------------------------------------
stop("tflplanner: the definition of F-14-2-4 does not hold: tfl_write_output(): F-14-2-4: a key it does not take:\n  - `plot`: a figure report's `plot:`, `plots:` and `compose:` (a figure designer's settings) is no longer read: write the figure's settings as its content's cards after its first card (`- labs: {...}`, `- theme: {...}`, `- scale_colour_manual: {...}`).\n  a figure report takes `spec_version`, `id`, `kind`, `label`, `template`, `codelists`, `data`, `analysis`, `content`, `tokens`, `page`, `figure`, `ggplot2_version`, `note`, `ai`.")

# the end of this run
options(tflplanner.run = NULL)
