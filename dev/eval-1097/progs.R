source("dev/eval-1097/setup.R")
d <- path.expand("~/scratch/e1097/st2/study"); st <- tfl_read_study_spec(d)
od <- path.expand("~/scratch/e1097/progs"); dir.create(od, showWarnings = FALSE)
for (id in c("T-DM1", "T-DM2", "F-KM1", "F-KM2")) {
  o <- tfl_resolve_output(tfl_read_output(file.path(d, "spec", "outputs", paste0(id, ".yml"))), st)
  ard <- if (startsWith(id, "T")) { a <- suppressWarnings(tfl_ard_code(st, output_id = id, save = FALSE, dir = d)); a[grep("^# ---- analyses", a):length(a)] }
  cc <- tfl_content_code(o, study = st)
  if (startsWith(id, "F")) cc <- cc[grep("^# ---- data", cc):length(cc)]
  all <- c(if (length(ard)) c("# ==== ARD program: its analyses ====", ard, ""), "# ==== report program: its content ====", cc)
  writeLines(all, file.path(od, paste0(id, ".R")))
  cat(sprintf("%s ard %d content %d (non-blank %d)\n", id, length(ard), length(cc), sum(nzchar(trimws(all)))))
}
