# the figure style of the company standards, the figures' packages, and the figure checks
source("programs/tfl/fig_setup.R")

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

# this figure's ARD (its own file, made by programs/ard/F-14-2-4.R)
ard <- read_ard("F-14-2-4")
# (the definition it was made from: the report records it)
ard_built <- ard_fingerprint("F-14-2-4")

# the figure content forest_hr()
content <- forest_hr(
  ard = ard,
  params = list(
    compare_layout = "colours",
    overall_label = "All subjects",
    x_label = "Hazard Ratio (95% CI), Drug X vs Control",
    size_by_n = FALSE,
    bold_headings = FALSE,
    n_text = TRUE,
    hr_cell = "{estimate:.2f} ({conf.low:.2f}, {conf.high:.2f})",
    conf_level = 0.95,
    axis_title_width = 50
  )
)
