# this report's rows of the study ARD (made by programs/ard/T-14-1-1C.R)
if (!file.exists("output/ard/report/T-14-1-1C.rds")) {
  stop("The study ARD has no rows for ", report_id, ": run programs/ard/T-14-1-1C.R first.")
}
ard <- readRDS("output/ard/report/T-14-1-1C.rds") |>
  dplyr::filter(output_id == report_id) |>
  dplyr::select(-c(output_id, population_id))
