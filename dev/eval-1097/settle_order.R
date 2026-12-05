# tflspec#1097 settling test 3: DM's order sensitivity -- a column header,
# the study's plan_blanks and plan_stub, and a max_rows that splits pages,
# in both forms (dm_table paginates inside the function, before the
# study's cards; form 1's plan_paginate_rows is a card ranked after them)
source("dev/eval-1097/build.R")
d <- ev_study("~/scratch/e1097/st6")
hdr <- c("col_header:", "      - {line: 1, cols: .values, span: each, text: \"{col}\"}",
         "      - {line: 2, cols: .values, span: each, text: \"(N={n})\"}")
cases <- list(P12 = c("max_rows: 12", hdr), P8 = c("max_rows: 8", hdr), P5 = c("max_rows: 5", hdr),
              P8N = "max_rows: 8",
              P8B = c("max_rows: 8", hdr, "labels: {AGE: \"Age (years)\", SEX: Sex}"))
ids <- character()
for (k in names(cases)) for (f in 1:2) {
  id <- paste0("T-", k, "-", f); ids <- c(ids, id)
  ev_report(d, id, c("dm_cards", "dm_fn")[f], args = cases[[k]])
}
# one more: a report card appended (blank lines after each group) in both
for (f in 1:2) {
  id <- paste0("T-BL-", f); ids <- c(ids, id)
  ev_report(d, id, c("dm_cards", "dm_fn")[f], args = c("max_rows: 8", hdr))
  cat(c("content:", "  - plan_blanks: {where: none}"), file = file.path(d, "spec/outputs", paste0(id, ".yml")),
      sep = "\n", append = TRUE)
}
res <- ev_build(d, ids)
body <- function(f) { x <- readLines(f, warn = FALSE); x[!grepl("[0-9]{2}:[0-9]{2}\\\\cell", x)] }
pages <- function(f) lengths(regmatches(paste(readLines(f, warn = FALSE), collapse = ""), gregexpr("\\\\sect\\b", paste(readLines(f, warn = FALSE), collapse = ""))))
for (k in c(names(cases), "BL")) {
  r <- unlist(res[paste0("T-", k, "-", 1:2)])
  if (any(startsWith(r, "ERROR"))) { cat(k, paste(r, collapse = " | "), "\n"); next }
  cat(sprintf("%-4s %s  pages %d / %d\n", k, if (identical(body(r[1]), body(r[2]))) "RTF identical (date line aside)" else "RTF DIFFERS",
              pages(r[1]) + 1L, pages(r[2]) + 1L))
}
st <- tfl_read_study_spec(d)
for (f in 1:2) {
  o <- tfl_resolve_output(tfl_read_output(file.path(d, "spec/outputs", paste0("T-P8-", f, ".yml"))), st)
  cc <- tfl_content_code(o, study = st); cat("\nT-P8-", f, ":\n", sep = ""); cat(cc[grep("^plan <-", cc):length(cc)], sep = "\n")
}
