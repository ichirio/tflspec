# ============================================================================
#  Program    : programs/ard/T-14-0-1.R
#  Output     : T-14-0-1 -> output/ard/report/T-14-0-1.rds
#  Analyses   : INFO (Study information)
#  Generated  : <masked>
# ============================================================================

stopifnot("run it from the study folder" = file.exists("study.yml"))
# this run of the program: the study's setup runs once in it
options(tflplanner.run = basename(tempfile("run")))
source("programs/study_setup.R")
# the ADaM it uses, as the study's setup reads them
adsl <- study$adam$adsl

report_id <- "T-14-0-1"

# ---- data ----
adsl <- order_levels(adsl)

# ---- analyses ----
# INFO: Study information
.ard_info <- local({
  data <- adsl
  facts <- c(
    "MedDRA version" = "Version 26.1",
    "WHODrug version" = "Global B3 March 2023",
    "First dose" = format(min(data$TRTSDT, na.rm = TRUE)),
    "Last dose" = format(max(data$TRTEDT, na.rm = TRUE)),
    "Data cut-off" = format(max(data$DCUTDT, na.rm = TRUE))
  )
  as_card(tibble(
    variable = "INFO", variable_level = as.list(names(facts)),
    context = "study_info", stat_name = "value", stat_label = "Value",
    stat = as.list(unname(facts)), fmt_fun = list(NULL),
    warning = list(NULL), error = list(NULL)
  ))
}) |>
  fmt_ard(fmt_default) |>
  tag_ard(report_id, "INFO")

ard <- .ard_info
# the report's ARD into its own file, with the fingerprint of its
# definition (tfl_ard_spec_hash())
save_ard(ard, report_id, definition = "0820eaaf560da85c6f929996a9a3ff5b")

# the end of this run
options(tflplanner.run = NULL)
