# this report's rows of the study ARD (made by programs/ard/T-14-3-1C.R)
ard <- readRDS("output/ard/report/T-14-3-1C.rds") |>
  dplyr::filter(output_id == report_id) |>
  dplyr::select(-c(output_id, analysis_id, population_id))
if (!nrow(ard)) {
  stop("The study ARD has no rows for ", report_id, ": run programs/ard/T-14-3-1C.R first.")
}
