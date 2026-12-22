# Moved out of tests/testthat/test-spec-cl-layers.R (attic).

test_that("a shift report's own code lists label its rows and columns (#647)", {
  skip_on_cran()
  skip_if_not_installed("rtfreporter")
  lv <- list(list(value = "LOW", label = "Low"), list(value = "NORMAL", label = "Normal"),
             list(value = "HIGH", label = "High"))
  d <- cll_study()
  f <- file.path(d, "spec", "outputs", "T-SH.yml")
  tfl_write_output(tfl_set_report_set(tfl_output("T-SH", "table", codelists = list(ANRIND = lv, BNRIND = lv),
    template = list(name = "shift", population = "SAF", where = 'PARAMCD == "ALT"',
                                                page_by = FALSE, levels = c("Low", "Normal", "High"))), "SAF"), f)
  st <- tfl_read_study_spec(d)
  ard <- suppressMessages(tfl_build_ard(st, output_id = "T-SH", dir = d, save = FALSE))
  ro <- tfl_resolve_output(tfl_read_output(f), st)
  t <- as.data.frame(suppressMessages(rtfreporter::plan_apply(tfl_content_run(ro, ard), "table")))
  # (the three levels written, then the Total row; no Missing row: a missing
  # baseline is out by default, missing_label = NULL)
  expect_identical(as.character(t$BNRIND), c("Low", "Normal", "High", "Total"))
  expect_identical(unique(sub("^.*____", "", grep("____", names(t), value = TRUE))),
                   c("Low", "Normal", "High"))
})
