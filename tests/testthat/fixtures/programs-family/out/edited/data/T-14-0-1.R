# this report's rows of the study ARD (made by programs/ard/T-14-0-1.R)
if (!file.exists("output/ard/report/T-14-0-1.rds")) {
  stop("The study ARD has no rows for ", report_id, ": run programs/ard/T-14-0-1.R first.")
}
ard <- readRDS("output/ard/report/T-14-0-1.rds") |>
  dplyr::filter(output_id == report_id) |>
  dplyr::select(-c(output_id, population_id))

# normalize and rework
data <- ard |> normalize_ard()
data <- data[!is.na(data$variable), , drop = FALSE]
