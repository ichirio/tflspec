# Example Pharma: this report's rows of output/ard/report/T-14-2-2.rds for T-14-2-2 (programs/tfl/T-14-2-2.R)
# this report's rows of the study ARD (made by programs/ard/T-14-2-2.R)
if (!file.exists("output/ard/report/T-14-2-2.rds")) {
  stop("The study ARD has no rows for ", report_id, ": run programs/ard/T-14-2-2.R first.")
}
ard <- readRDS("output/ard/report/T-14-2-2.rds") |>
  dplyr::filter(output_id == report_id) |>
  dplyr::select(-c(output_id, population_id))

# normalize and rework
data <- ard |> normalize_ard()
data <- local({
  # row labels: the median, and the event-free probability by day (day 0 left out)
  is_time <- data$variable == "time"
  data$.label[data$variable == "prob"] <- "Median (95% CI)"
  data$.label[is_time] <- paste("Day", as.character(data$variable_level[is_time]))
  data <- data[!(is_time & as.character(data$variable_level) == "0"), ]
  data
})
