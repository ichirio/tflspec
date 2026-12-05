# tflspec#1097 settling test 2: DM's traceability, form 1 vs form 2 -- the
# ARD spec's analyses, the ARS each makes, the built ARD's analysis ids
source("dev/eval-1097/build.R")
d <- ev_study("~/scratch/e1097/st5")
ev_report(d, "T-DM1", "dm_cards"); ev_report(d, "T-DM2", "dm_fn")
st <- tfl_read_study_spec(d)
for (id in c("T-DM1", "T-DM2")) {
  cat("\n====", id, "====\n")
  sp <- suppressWarnings(tflspec:::.ard_spec_of_study(st, output_id = id)$spec)
  a <- sp$analyses
  print(a[, intersect(c("analysis_id", "method", "variables", "by", "statistics"), names(a))], right = FALSE)
  ars <- tryCatch(suppressWarnings(tfl_ars(sp, dir = d)), error = function(e) e)
  if (inherits(ars, "error")) { cat("tfl_ars():", conditionMessage(ars), "\n"); next }
  re <- ars
  an <- re$analyses %||% re$reporting_event$analyses
  cat("ARS analyses:", length(an), "\n")
  for (x in an) cat(sprintf("  %-12s variable %-8s method %-28s groupings %s\n", x$id, x$variable %||% "-",
                            x$methodId %||% "-", paste(vapply(x$orderedGroupings %||% list(), function(g) g$groupingId %||% "", ""), collapse = ",")))
  ms <- re$methods %||% list()
  for (m in ms) cat(sprintf("  method %-28s operations %s %s\n", m$id, paste(vapply(m$operations %||% list(), function(o) o$id %||% "", ""), collapse = ","),
                            if (!is.null(m$codeTemplate)) "(codeTemplate)" else ""))
  ck <- tryCatch(tfl_check_ars(ars), error = function(e) conditionMessage(e))
  cat("tfl_check_ars():"); print(if (is.data.frame(ck)) table(ck$level) else ck)
  if (is.data.frame(ck) && nrow(ck)) print(utils::head(ck, 8), right = FALSE)
  um <- tryCatch(tfl_ars_unmapped(ars), error = function(e) conditionMessage(e)); cat("unmapped:\n"); print(um)
}
res <- ev_build(d, c("T-DM1", "T-DM2"))
for (id in c("T-DM1", "T-DM2")) {
  a <- readRDS(file.path(d, "rtf", paste0(id, "-ard.rds")))
  cat("\n", id, "ARD rows by analysis_id:\n"); print(table(a$analysis_id, a$variable))
}
