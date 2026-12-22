# Example Pharma: this report's rows of output/ard/report/T-14-3-1C.rds for T-14-3-1C (programs/tfl/T-14-3-1C.R)
# this report's rows of the study ARD (made by programs/ard/T-14-3-1C.R)
if (!file.exists("output/ard/report/T-14-3-1C.rds")) {
  stop("The study ARD has no rows for ", report_id, ": run programs/ard/T-14-3-1C.R first.")
}
ard <- readRDS("output/ard/report/T-14-3-1C.rds") |>
  dplyr::filter(output_id == report_id) |>
  dplyr::select(-c(output_id, population_id))

data <- normalize_ard(ard)
# Example Pharma: the company's normalization
data <- data[!is.na(data$stat), , drop = FALSE]
