# ============================================================================
#  Program    : programs/tfl/L-91.R
#  Output     : L-91 (listing) -> output/tfl/L-91.rtf
#  Generated  : <masked>
#  The data and content parts are your code where its steps are; the report part is written from spec/.
# ============================================================================

stopifnot("run it from the study folder" = file.exists("study.yml"))
# this run of the program: the study's setup runs once in it
options(tflplanner.run = basename(tempfile("run")))
# the study's setup: its packages, data, helpers and rounding, the reports' page
source("programs/study_setup.R")
# the ADaM it uses, as the study's setup reads them
adsl <- study$adam$adsl

report_id <- "L-91"

# ---- data: your code -------------------------------------------------------
# the report's data: ADSL (data catalog)

# your code: leaves `data`
data <- adsl[adsl$AGE > 60, ]

data <- report_data(data, "data")

# ---- content: the listing --------------------------------------------------
# its order; dates as they print
data <- data |>
  arrange(USUBJID) |>
  mutate(across(where(~ inherits(.x, c("Date", "POSIXt"))), format))

lst <- listing_spec(
  list(listing_col("USUBJID"), listing_col("AGE")),
  type = "multiline"
)
content <- as_rtftables(data, listing = lst)

# ---- report ----------------------------------------------------------------
# the report, as spec/outputs/L-91.yml defines it
doc <- rtf_document(
  program_fallback = file.path(path_programs_tfl, report_id),
  tokens = list(OUTPUT_LABEL = "Listing 91", OUTPUT_TITLE = "", OUTPUT_POPULATION = ""),
  file = "output/tfl/L-91.rtf"
) |>
  rtf_section(header = header_page_standard, footer = footer_page_standard) |>
  rtf_tables(content)
generate_rtfreport(doc, file.path(path_tfl, paste0(report_id, ".rtf")), overwrite = TRUE)
record_report(report_id, empty = nrow(data) == 0)

# the end of this run
options(tflplanner.run = NULL)
