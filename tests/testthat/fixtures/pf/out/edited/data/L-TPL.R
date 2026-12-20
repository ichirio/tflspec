# ---- input data ----
adae <- readRDS("data/adam/adae.rds")
adae <- blank_as_na(adae)

# ---- data ----
# its records, in its order; dates as they print
data <- adae |>
  order_levels() |>
  dplyr::mutate(
    dplyr::across(dplyr::where(~ inherits(.x, c("Date", "POSIXt"))), format)
  )

lst <- listing_spec(
  list(
    listing_col("USUBJID", label = "Subject"),
    listing_col("AEDECOD", width = 30, label = "Term")
  ),
  type = "multiline"
)
content <- as_rtftables(data, listing = lst, max_rows = 22)
