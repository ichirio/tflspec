eair_tab <- function(p) {
  t <- as.data.frame(suppressMessages(rtfreporter::plan_apply(p, "table")))
  t[] <- lapply(t, function(v) if (is.factor(v)) as.character(v) else v)
  t
}
eair_skip <- function() {
  skip_if_not_installed("cards")
  skip_if_not_installed("cardx")
  skip_if_not_installed("dplyr")
}

test_that("in a study: the ARD program runs, the table from its ARD", {
  skip_on_cran()
  eair_skip()
  skip_if_not_installed("haven")
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE))
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adae")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)),
                     file.path(d, "adam", paste0(x, ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = "EAIR-1")
  copy_series_templates(d, series = "tflspec_v1")
  o <- tfl_set_report_set(tfl_output("T-9-3", "table", label = "EAIR by SOC and PT", template = list(name = "ae_eair", population = "SAF")), "SAF")
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-9-3.yml"))
  st <- tfl_read_study_spec(d)
  ard <- suppressMessages(tfl_build_ard(st, output_id = "T-9-3", dir = d, save = FALSE))
  expect_true(nrow(ard) > 0L)
  ro <- tfl_resolve_output(tfl_read_output(file.path(d, "spec", "outputs", "T-9-3.yml")), st)
  t <- eair_tab(suppressMessages(tfl_content_run(ro, ard)))
  expect_true(nrow(t) > 0L)
  expect_identical(t$group1[1L], "Any TEAE")
})
