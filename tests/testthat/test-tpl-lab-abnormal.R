# lab_abnormal: subjects with laboratory values in abnormal categories, n/N (%)

# (the sample ADLB has no PARAMN: the parameters by name)
la_args <- list(population = "SAF", levels = c("LOW", "HIGH"), where = "ONTRTFL == \"Y\"",
                param_order = NULL)
la_tab <- function(p) {
  t <- as.data.frame(suppressMessages(rtfreporter::plan_apply(p, "table")))
  t[] <- lapply(t, function(v) if (is.factor(v)) as.character(v) else v)
  t
}
la_skip <- function() {
  skip_if_not_installed("cards")
  skip_if_not_installed("dplyr")
}

test_that("in a study: the ARD program runs, the table from its ARD", {
  skip_on_cran()
  la_skip()
  skip_if_not_installed("haven")
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE))
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adlb")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)),
                     file.path(d, "adam", paste0(x, ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = "LA-1")
  copy_series_templates(d, series = "tflspec_v1")
  o <- tfl_set_report_set(tfl_output("T-9-3", "table", label = "Laboratory abnormalities", template = c(list(name = "lab_abnormal"), la_args)), "SAF")
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-9-3.yml"))
  st <- tfl_read_study_spec(d)
  ard <- suppressMessages(tfl_build_ard(st, output_id = "T-9-3", dir = d, save = FALSE))
  expect_true(nrow(ard) > 0L)
  ro <- tfl_resolve_output(tfl_read_output(file.path(d, "spec", "outputs", "T-9-3.yml")), st)
  t <- la_tab(suppressMessages(tfl_content_run(ro, ard)))
  expect_true(nrow(t) > 0L)
  expect_identical(unique(t$label), c("LOW", "HIGH"))
  expect_length(unique(t$group), 6L)
})
