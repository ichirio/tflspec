source("dev/eval-1097/build.R")
d <- ev_study("~/scratch/e1097/st3")
ka <- c("by: TRT01P", "population: ITT", "x_breaks: [0, 6, 12, 18, 24]")
add <- function(id, tpl, more) { ev_report(d, id, tpl, kind = "figure", args = ka)
  cat(c("content:", more), file = file.path(d, "spec", "outputs", paste0(id, ".yml")), sep = "\n", append = TRUE) }
add("F-C1", "km_1", "  - add_censor_mark: {shape: 3, size: 2, stroke: 0.6}")
add("F-C2", "km_fn", "  - km_plot: {censor_size: 2}")
st <- tfl_read_study_spec(d)
for (id in c("F-C1", "F-C2")) {
  o <- tryCatch(tfl_resolve_output(tfl_read_output(file.path(d, "spec", "outputs", paste0(id, ".yml"))), st), error = conditionMessage)
  if (is.character(o)) { cat(id, "RESOLVE ERROR:", o, "\n"); next }
  print(o)
  cc <- tryCatch(tfl_content_code(o, study = st), error = conditionMessage); cat(cc[max(1, grep("^content <-", cc)):length(cc)], sep = "\n")
}
print(ev_build(d, c("F-C1", "F-C2")))
