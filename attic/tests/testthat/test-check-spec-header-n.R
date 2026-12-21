# Moved out of tests/testthat/test-check-spec-header-n.R (attic).

test_that("a template report's header N is its template's: no row, never an analysis to add (#1052)", {
  # (the same report as a code SPEC has its warning; written by a template, none)
  expect_identical(nrow(.check_header_n_rows(hn_report(list(hn_pop)), "T")), 1L)
  expect_null(.check_header_n_rows(hn_report(list(hn_pop)), "T", template = "hierarchical"))
  # a series template's: its BIGN item, no row; a template with none (a
  # company's): a warning naming the template, never an analysis to add
  expect_null(.check_header_n_rows(hn_report(list(hn_bign("SEX"), hn_pop)), "T", template = "co_v1/co_hier"))
  p <- .check_header_n_rows(hn_report(list(hn_pop)), "T", template = "co_v1/co_hier")
  expect_identical(nrow(p), 1L)
  expect_identical(p$level, "warning")
  expect_match(p$message, "co_v1/co_hier makes none", fixed = TRUE)
  expect_match(p$message, "col_header_n_data", fixed = TRUE)
  expect_false(grepl("Add the analysis", p$message, fixed = TRUE))
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  d <- file.path(withr::local_tempdir(), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adae")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)), file.path(d, "adam", paste0(x, ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = "HN-1")
  # (its copy of the series, until the AI's study init copies one: plan 22.5)
  file.copy(test_path("fixtures", "ai-init", "series"), file.path(d, "spec"), recursive = TRUE)
  invisible(copy_series_templates(d, "tflspec_v1/t_hierarchy"))
  outs <- file.path(d, "spec", "outputs")
  # a catalog template whose header says {n} and that makes no BIGN (its N
  # from its own ARD, `header_n`), and a series one (its BIGN, counted on
  # col_header_n_data's row): no header-N row for either
  tfl_write_output(tfl_set_report_set(tfl_output("T-AE1", "table", label = "AEs",
                              template = list(name = "hierarchical", args = tflspec:::.tpl_examples$hierarchical)), "SAF"),
                   file.path(outs, "T-AE1.yml"))
  ser <- tfl_output("T-AE2", "table", label = "AEs",
                    template = list(name = "tflspec_v1/t_hierarchy",
                                    args = list(population = "SAF", from = "ADAE", by = "TRT01A",
                                                hierarchy = c("AEBODSYS", "AEDECOD"))))
  tfl_write_output(ser, file.path(outs, "T-AE2.yml"))
  p <- suppressWarnings(tfl_check_spec(d, adam = FALSE, build = TRUE))
  expect_false(any(p$item %in% "plan_col_header(header)"))
  expect_identical(tfl_check_reports(p)$level, c("OK", "OK"))
  # the series report with the analysis the advice once asked for: its row
  # of the template's id merges with the template's (P7), one BIGN -- no
  # "not both", no header-N row
  ser$ard <- list(analyses = list(list(id = "BIGN", method = "categorical", data = "adsl_sub",
                                       variables = list("TRT01A"))))
  tfl_write_output(ser, file.path(outs, "T-AE2.yml"))
  p <- suppressWarnings(tfl_check_spec(d, "T-AE2", adam = FALSE))
  expect_false(any(grepl("not both", p$message, fixed = TRUE)))
  expect_false(any(p$item %in% "plan_col_header(header)"))
})
