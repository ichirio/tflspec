# Shared by test-template-to-spec-run.R and test-golden-rtf.R: a study of the
# bundled data, a catalog template's report, and child Rs that build the
# reports side by side.

# a study of the bundled ADaM data (tflplanner::tfl_ai_study_init()'s files), in
# `root`/study
tsr_study <- function(root) {
  d <- file.path(root, "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adae", "adlb", "advs", "adtte", "adrs", "adtr", "adex")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)),
                     file.path(d, "adam", paste0(x, ".xpt")))
  }
  # (pk_conc's concentrations: helper-pk.R)
  haven::write_xpt(tflspec:::.ai_chr(pk_adpc(tflspec::adsl)), file.path(d, "adam", "adpc.xpt"))
  .test_study_init(d, adam = "adam", study_id = "TSR-1")
  # (its copy of the series: one that writes its own page and cards, those
  # tflplanner::tfl_ai_study_init() wrote in spec/defaults.yml before plan 23 P4 -- the
  # golden files' page; a new study takes the series' page, canon 582c662)
  root <- tflspec:::.study_series_root(d)
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  file.copy(test_path("fixtures", "ai-init", "series", "tflspec_v1"), root, recursive = TRUE)
  d
}
