# a fictional study for tflspec#1097: adsl/adtte, the whole tflspec_v1 copy (R/ too)
pkgload::load_all(".", quiet = TRUE)
ev_study <- function(root = "~/scratch/e1097/st1") {
  root <- path.expand(root); unlink(root, recursive = TRUE); dir.create(root)
  d <- file.path(root, "study"); dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adtte")) haven::write_xpt(tflspec:::.ai_chr(get(x)), file.path(d, "adam", paste0(x, ".xpt")))
  suppressMessages(tfl_ai_study_init(d, adam = "adam", study_id = "EV-1"))
  dir.create(file.path(d, "spec", "series"), recursive = TRUE, showWarnings = FALSE)
  file.copy(normalizePath("inst/series/tflspec_v1"), file.path(d, "spec", "series"), recursive = TRUE)
  d
}
ev_report <- function(d, id, template, kind = "table", args = character()) {
  writeLines(c(paste0("id: ", id), paste0("kind: ", kind), paste0("label: ", id), "template:",
               paste0("  name: tflspec_v1/", template), if (length(args)) c("  args:", paste0("    ", args))),
             file.path(d, "spec", "outputs", paste0(id, ".yml")))
}
