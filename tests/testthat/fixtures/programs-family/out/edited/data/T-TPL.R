# this report's rows of the study ARD (made by programs/ard/T-TPL.R)
if (!file.exists("output/ard/report/T-TPL.rds")) {
  stop("The study ARD has no rows for ", report_id, ": run programs/ard/T-TPL.R first.")
}
ard <- readRDS("output/ard/report/T-TPL.rds") |>
  dplyr::filter(output_id == report_id) |>
  dplyr::select(-c(output_id, population_id))
