source("dev/eval-1097/setup.R")
d <- path.expand("~/scratch/e1097/st2/study")
for (t in c("km_1", "km_fn", "dm_cards", "dm_fn")) {
  a <- tryCatch(tfl_arg_defs(template = paste0("tflspec_v1/", t), study_dir = d), error = conditionMessage)
  cat(t, if (is.character(a)) a else sprintf("params %d", nrow(a)), "\n")
}
cat("tfl_schema('km_plot') unscoped:", is.null(tfl_schema("km_plot")), "\n")
a <- tryCatch(tfl_arg_defs(fn = "km_plot"), error = conditionMessage); cat("tfl_arg_defs(fn = 'km_plot'):", if (is.character(a)) a else nrow(a), "\n")
o <- tfl_output("F-X", "figure", template = list(name = "tflspec_v1/km_fn"))
a <- tflspec:::.with_series_fns(o, tfl_arg_defs(fn = "km_plot"), study_dir = d); cat("scoped tfl_arg_defs(fn = 'km_plot') rows:", nrow(a), "\n")
a <- tflspec:::.with_series_fns(o, tfl_arg_defs(fn = "ggsurvfit"), study_dir = d); cat("ggsurvfit rows:", nrow(a), "\n")
ex <- getNamespaceExports("tflspec"); cat(grep("^tfl_ai_(kit|prepare|templates|template)", ex, value = TRUE), "\n")
