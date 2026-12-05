# tflspec#1097 form 3: DM as a definition table analysed row by row
# (dm_rows_a: a rows param; dm_rows_b: the series' file dm_rows.yml)
# against form 1 (dm_cards): the base, the report-level changes, the ARS
# and the built ARD's analysis ids
source("dev/eval-1097/build.R")
d <- ev_study("~/scratch/e1097/st7")
rows <- function(...) c("dm_rows:", paste0("      - ", c(...)))
R_AGE <- "{analysis_id: AGE, variable: AGE, type: continuous, statistics: \"N|mean|sd|median|min|max\"}"
R_AGEQ <- "{analysis_id: AGE, variable: AGE, type: continuous, statistics: \"N|mean|sd|median|p25|p75|min|max\"}"
R_GR <- "{analysis_id: AGEGR1, variable: AGEGR1, type: categorical}"
R_SEX <- "{analysis_id: SEX, variable: SEX, type: categorical}"
R_RACE <- "{analysis_id: RACE, variable: RACE, type: categorical}"
R_ETH <- "{analysis_id: ETHNIC, variable: ETHNIC, type: categorical}"
cells_q <- c("cells:", "      \"n\": \"{N}\"", "      Mean (SD): \"{mean} ({sd})\"", "      Median: \"{median}\"",
             "      Q1, Q3: \"{p25}, {p75}\"", "      Min, Max: \"{min}, {max}\"")
cases <- list(
  BASE = list(f1 = character(), f3 = character()),
  ADD = list(f1 = "categorical: [AGEGR1, SEX, RACE, ETHNIC]", f3 = rows(R_AGE, R_GR, R_SEX, R_RACE, R_ETH)),
  DROP = list(f1 = "categorical: [AGEGR1, SEX]", f3 = rows(R_AGE, R_GR, R_SEX)),
  ORDER = list(f1 = "categorical: [SEX, AGEGR1, RACE]", f3 = rows(R_AGE, R_SEX, R_GR, R_RACE)),
  FMT = list(f1 = "formats: {\"AGE:mean\": 2}", f3 = "formats: {\"AGE:mean\": 2}"),
  STAT = list(f1 = NULL, f3 = c(rows(R_AGEQ, R_GR, R_SEX, R_RACE), cells_q)))
ids <- character()
for (k in names(cases)) {
  if (!is.null(cases[[k]]$f1)) { ev_report(d, paste0("T-", k, "-1"), "dm_cards", args = cases[[k]]$f1); ids <- c(ids, paste0("T-", k, "-1")) }
  ev_report(d, paste0("T-", k, "-3"), "dm_rows_a", args = cases[[k]]$f3); ids <- c(ids, paste0("T-", k, "-3"))
}
# form 1's statistic change: its template (a study template over dm_cards: the CONT row's statistics and the cells)
writeLines(c("name: dm_cards_q", "label: DM with Q1 Q3", "extends: dm_cards", "params:",
             "  cells:", "    default:", "      \"n\": \"{N}\"", "      Mean (SD): \"{mean} ({sd})\"", "      Median: \"{median}\"",
             "      Q1, Q3: \"{p25}, {p75}\"", "      Min, Max: \"{min}, {max}\"",
             "analysis:", "  - id: CONT", "    statistics: [N, mean, sd, median, p25, p75, min, max]"),
           file.path(d, "spec/series/tflspec_v1/templates/dm_cards_q.yml"))
ev_report(d, "T-STAT-1", "dm_cards_q"); ids <- c(ids, "T-STAT-1")
ev_report(d, "T-BASE-3B", "dm_rows_b"); ids <- c(ids, "T-BASE-3B")
res <- ev_build(d, ids)
body <- function(f) { x <- readLines(f, warn = FALSE); x[!grepl("[0-9]{2}:[0-9]{2}\\\\cell", x)] }
cat("\ncase   form 3a vs form 1\n")
for (k in names(cases)) {
  r <- c(res[[paste0("T-", k, "-1")]], res[[paste0("T-", k, "-3")]])
  cat(sprintf("%-6s %s\n", k, if (any(startsWith(r, "ERROR"))) paste(r, collapse = " | ") else
    if (identical(body(r[1]), body(r[2]))) "RTF identical" else "RTF DIFFERS"))
}
cat(sprintf("%-6s %s\n", "3B", if (identical(body(res[["T-BASE-1"]]), body(res[["T-BASE-3B"]]))) "RTF identical (form 3b base)" else "DIFFERS"))
for (id in c("T-ADD-3", "T-STAT-3")) { a <- readRDS(file.path(d, "rtf", paste0(id, "-ard.rds"))); cat("\n", id, "analysis ids:", names(table(a$analysis_id)), "\n") }
st <- tfl_read_study_spec(d)
for (id in c("T-BASE-1", "T-BASE-3", "T-BASE-3B")) {
  sp <- suppressWarnings(tflspec:::.ard_spec_of_study(st, output_id = id)$spec)
  ars <- suppressWarnings(tfl_ars(sp, dir = d))
  cat("\n====", id, "ARS analyses:", length(ars$analyses), "\n")
  for (x in ars$analyses) cat(sprintf("  %-14s variable %-8s method %s\n", x$id, x$variable %||% "-", x$methodId %||% "-"))
  for (m in ars$methods) cat(sprintf("  method %-22s operations %d %s\n", m$id, length(m$operations %||% list()), if (!is.null(m$codeTemplate)) "(codeTemplate)" else ""))
  um <- tfl_ars_unmapped(ars); um <- um[um$item != "purpose", ]
  cat("  unmapped (purpose aside):\n"); print(um, right = FALSE)
}
cat("\nparams a report sees:\n")
for (t in c("dm_cards", "dm_rows_a", "dm_rows_b")) {
  a <- tfl_arg_defs(template = paste0("tflspec_v1/", t), study_dir = d)
  cat(sprintf("  %-10s %d params; the table param: %s\n", t, nrow(a), paste(intersect(a$arg %||% a$name, c("dm_rows", "dm_rows_file", "continuous", "categorical")), collapse = ", ")))
}
