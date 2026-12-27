# ============================================================================
#  Program    : programs/tfl/L-TPL.R
#  Output     : L-TPL (listing) -> output/tfl/L-TPL.rtf
#  Description: AE listing
#  Generated  : <masked>
#  The data part makes `content`; the report part is written from spec/.
# ============================================================================

stopifnot("run it from the study folder" = file.exists("study.yml"))
# this run of the program: the study's setup runs once in it
options(tflplanner.run = basename(tempfile("run")))
# the study's setup: its packages, data, helpers and rounding, the reports' page
source("programs/study_setup.R")
# the ADaM it uses, as the study's setup reads them
adae <- study$adam$adae

report_id <- "L-TPL"

# ---- data: the listing's pages ---------------------------------------------
# ---- data ----
# its records, in its order; dates as they print
data <- adae |>
  order_levels() |>
  mutate(across(where(~ inherits(.x, c("Date", "POSIXt"))), format))

lst <- listing_spec(
  list(
    listing_col("USUBJID", label = "Subject"),
    listing_col("AEDECOD", width = 30, label = "Term")
  ),
  type = "multiline"
)
content <- as_rtftables(data, listing = lst, max_rows = 22)

# ---- report ----------------------------------------------------------------
# the report, as spec/outputs/L-TPL.yml defines it
doc <- rtf_document(
  program_fallback = file.path(path_programs_tfl, report_id),
  tokens = list(OUTPUT_LABEL = "L-TPL", OUTPUT_TITLE = "", OUTPUT_POPULATION = ""),
  file = "output/tfl/L-TPL.rtf"
) |>
  rtf_section(header = header_page_standard, footer = footer_page_standard) |>
  rtf_tables(content)
generate_rtfreport(doc, file.path(path_tfl, paste0(report_id, ".rtf")), overwrite = TRUE)
record_report(report_id, empty = nrow(data) == 0)

# the end of this run
options(tflplanner.run = NULL)
