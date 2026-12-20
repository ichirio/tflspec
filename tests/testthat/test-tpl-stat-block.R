sb_tab <- function(p) {
  t <- as.data.frame(suppressMessages(rtfreporter::plan_apply(p, "table")))
  t[] <- lapply(t, function(v) if (is.factor(v)) as.character(v) else v)
  t
}
sb_skip <- function() {
  skip_if_not_installed("cards")
  skip_if_not_installed("cardx")
  skip_if_not_installed("rtfreporter")
}
sb_cells <- list(N = "{N}", "ORR(%) 95%CI" = c("{n} ({estimate:.1f%})", "{conf.low:.1f%}, {conf.high:.1f%}"))

test_that("in a study: the report's own ARD built, the table made from it", {
  skip_on_cran()
  sb_skip()
  skip_if_not_installed("haven")
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE))
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adrs")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)),
                     file.path(d, "adam", paste0(x, ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = "SB-1")
  copy_init_series(d)
  o <- tfl_output("T-SB", "table",
    ard = list(
      analysis_data = list(list(id = "adrs_bor", from = "ADRS", population = "ITT",
                                where = tfl_r("PARAMCD == \"BOR\""),
                                derive = tfl_r("RESP = AVALC %in% c(\"CR\", \"PR\")"))),
      analyses = list(list(id = "ORR", method = "proportion_ci", data = "adrs_bor", by = "TRT01P",
                           variables = "RESP"))),
    template = list(name = "stat_block", by = "TRT01P", variable = "RESP", cells = sb_cells))
  f <- file.path(d, "spec", "outputs", "T-SB.yml")
  tfl_write_output(o, f)
  st <- tfl_read_study_spec(d)
  ard <- suppressMessages(tfl_build_ard(st, output_id = "T-SB", dir = d, save = FALSE))
  t <- sb_tab(suppressMessages(tfl_content_run(tfl_resolve_output(tfl_read_output(f), st), ard)))
  expect_identical(t[["Drug X____ORR(%) 95%CI"]], c("32 (39.0)", "27.9, 50.2"))
  expect_identical(t[["Control____ORR(%) 95%CI"]], c("14 (17.9)", "8.8, 27.1"))
})
