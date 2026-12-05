# tflspec#1097 settling test 1: km_1, km_ids (km_1 with card ids), km_hybrid
# (km_ids + km_legend_theme()) and km_fn, on the same reports and changes;
# and a report that replaces the censor card by its id.
source("dev/eval-1097/build.R")
d <- ev_study("~/scratch/e1097/st4")
ka <- c("by: TRT01P", "population: ITT", "x_breaks: [0, 6, 12, 18, 24]")
forms <- c(a = "km_1", b = "km_ids", c = "km_hybrid", d = "km_fn")
cases <- list(
  BASE = character(), RT = "risktable: false", LEG = "legend_position: top",
  IN = c("legend_position: inside", "legend_inside: bottom_left", "legend_title: Arm"),
  MED = "median_line: true", BAND = "conf_band: pointwise",
  COL = "colours: {Drug X: \"#1b9e77\", Control: \"#d95f02\"}")
ids <- character()
for (k in names(cases)) for (f in names(forms)) {
  id <- paste0("F-", k, "-", f); ids <- c(ids, id)
  ev_report(d, id, forms[[f]], kind = "figure", args = c(ka, cases[[k]]))
}
# the censor card changed by a study template that extends each form (a
# report's own card takes no id: R/spec_outputs.R): km_ids and km_hybrid
# replace the card of id censor; km_1 (no ids) appends one; km_fn's
# function card is not a creator, so a second km_plot card is appended
tdir <- file.path(d, "spec", "series", "tflspec_v1", "templates")
child <- list(
  a = c("  - add_censor_mark: {shape: 3, size: 2, stroke: 0.6}"),
  b = c("  - add_censor_mark: {shape: 3, size: 2, stroke: 0.6}", "    id: censor"),
  c = c("  - add_censor_mark: {shape: 3, size: 2, stroke: 0.6}", "    id: censor"),
  d = c("  - km_plot: {censor_size: 2}"))
for (f in names(forms)) {
  nm <- paste0("cen_", f)
  writeLines(c(paste0("name: ", nm), paste0("label: censor size 2 over ", forms[[f]]),
               paste0("extends: ", forms[[f]]), "content:", child[[f]]), file.path(tdir, paste0(nm, ".yml")))
  id <- paste0("F-CEN-", f); ids <- c(ids, id)
  ev_report(d, id, nm, kind = "figure", args = ka)
}
# the reference for the censor change: km_ids with the series' censor_size 2
st_ref <- ev_study("~/scratch/e1097/st4ref")
v <- readLines(file.path(st_ref, "spec/series/tflspec_v1/series.yml"))
i <- grep("^  censor_size: ", v)[1L]  # (the values: block's, not descriptions:)
v[i] <- "  censor_size: 2"
writeLines(v, file.path(st_ref, "spec/series/tflspec_v1/series.yml"))
ev_report(st_ref, "F-CENREF", "km_1", kind = "figure", args = ka)
ref <- ev_build(st_ref, "F-CENREF")
res <- ev_build(d, ids)
out <- file.path(d, "rtf")
md5 <- function(f) if (file.exists(f)) unname(tools::md5sum(f)) else NA
rtf_body <- function(f) { x <- readLines(f, warn = FALSE); paste(x[!grepl("[0-9]{2}:[0-9]{2}\\\\cell", x)], collapse = "\n") }
cat("case   km_1 vs km_ids  km_1 vs km_hybrid  km_1 vs km_fn   (PNG md5; RTF without the date line)\n")
for (k in c(names(cases), "CEN")) {
  f <- file.path(out, paste0("F-", k, "-", names(forms), ".png"))
  r <- file.path(out, paste0("F-", k, "-", names(forms), ".rtf"))
  cmpf <- function(j) {
    e <- res[[paste0("F-", k, "-", names(forms)[j])]]
    if (startsWith(e, "ERROR")) return(substr(e, 1, 60))
    paste(if (identical(md5(f[1]), md5(f[j]))) "png=" else "png!", if (identical(rtf_body(r[1]), rtf_body(r[j]))) "rtf=" else "rtf!")
  }
  cat(sprintf("%-5s  %-14s  %-17s  %s\n", k, cmpf(2), cmpf(3), cmpf(4)))
}
rf <- file.path(st_ref, "rtf", "F-CENREF.png")
cat("\nthe censor change against the reference (series censor_size 2):\n")
for (f in names(forms)) cat(sprintf("  %-9s %s\n", forms[[f]],
  if (identical(md5(file.path(out, paste0("F-CEN-", f, ".png"))), md5(rf))) "same as the reference" else "differs"))
# the cards of the censor reports as resolved
st <- tfl_read_study_spec(d)
for (f in c("a", "b", "c", "d")) {
  o <- tfl_resolve_output(tfl_read_output(file.path(d, "spec/outputs", paste0("F-CEN-", f, ".yml"))), st)
  cc <- tryCatch(tfl_content_code(o, study = st), error = conditionMessage)
  cat("\n", forms[[f]], ":", grep("add_censor_mark|km_plot\\(|censor_size", cc, value = TRUE), sep = "\n")
}
