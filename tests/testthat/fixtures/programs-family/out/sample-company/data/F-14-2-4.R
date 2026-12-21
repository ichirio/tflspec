# the figure style of the company standards, the figures' packages, and the figure checks
source("programs/tfl/fig_setup.R")

# the data: ADTTE, ADSL (data catalog)
adtte <- readRDS("data/adam/adtte.rds")
adtte <- blank_as_na(adtte)
adsl <- readRDS("data/adam/adsl.rds")
adsl <- blank_as_na(adsl)

# the report's analysis data (its ARD definition)
# ---- input data ----
adsl <- readRDS("data/adam/adsl.rds") |>
  blank_as_na() |>
  order_levels()
adtte <- readRDS("data/adam/adtte.rds") |>
  blank_as_na() |>
  order_levels(from = adsl)

# ---- data ----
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
# (the definition it was made from: the report records it, #293)
ard_built <- ard_fingerprint("F-14-2-4")

# the figure's key does not hold:
stop("tfl_write_output(): F-14-2-4: a key it does not take:\n  - `plot`: a figure report's `plot:`, `plots:` and `compose:` (a figure designer's settings) is no longer read: write the figure's settings as its content's cards after its first card (`- labs: {...}`, `- theme: {...}`, `- scale_colour_manual: {...}`).\n  a figure report takes `spec_version`, `id`, `kind`, `label`, `template`, `codelists`, `data`, `analysis`, `content`, `tokens`, `page`, `figure`, `ggplot2_version`, `note`, `ai`.")
