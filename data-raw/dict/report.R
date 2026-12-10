# The function dictionary's drift report (tflspec#1075): which recorded
# differences (inst/dict/arg_changes.csv) touch an argument the dictionary
# describes, and which arguments a newer version adds to a described
# function with no row of their own.  Read it after diff.R changes the file.
#
#   Rscript data-raw/dict/report.R
pkgload::load_all(".", quiet = TRUE, export_all = FALSE)
r <- tflspec:::.dict_drift_report()
cat("Described arguments a version does not have:\n")
print(r$curated, row.names = FALSE)
cat("\nArguments a newer version adds to a described function, not described:\n")
print(r$uncurated, row.names = FALSE)
