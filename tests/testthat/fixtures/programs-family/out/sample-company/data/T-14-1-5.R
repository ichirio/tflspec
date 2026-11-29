# Example Pharma: this report's rows of output/ard/report/T-14-1-5.rds for T-14-1-5 (programs/tfl/T-14-1-5.R)
# this report's rows of the study ARD (made by programs/ard/T-14-1-5.R)
ard <- readRDS("output/ard/report/T-14-1-5.rds") |>
  dplyr::filter(output_id == report_id) |>
  dplyr::select(-c(output_id, analysis_id, population_id))
if (!nrow(ard)) {
  stop("The study ARD has no rows for ", report_id, ": run programs/ard/T-14-1-5.R first.")
}

data <- normalize_ard(ard)
# Example Pharma: the company's normalization
data <- data[!is.na(data$stat), , drop = FALSE]
