# Moved out of tests/testthat/test-template-study-sources.R (attic).

ss_an <- function(ro, id) Filter(function(a) identical(a$id, id), ro$ard$analyses)[[1L]]

test_that("study.yml's settings: treatment: the templates' by", {
  s <- ss_study("TRT01P")
  ro <- ss_resolve("hierarchical", ae_soc_args(), s)
  expect_identical(ss_an(ro, "AE")$by, "TRT01P")
  # the report's own by wins
  ro <- suppressMessages(ss_resolve("hierarchical", ae_soc_args(by = "SEX"), s))
  expect_identical(ss_an(ro, "AE")$by, "SEX")
  # demog, summary, disposition, ae_overview, param_change: `by` is required, never the
  # study's treatment (canon 1.14)
  for (nm in c("summary", "disposition", "ae_overview", "param_change")) {
    expect_null(tfl_template_params(nm)$by$study, info = nm)
  }
  expect_error(ss_resolve("summary", list(continuous = "AGE"), s), "needs 'by'")
  expect_error(ss_resolve("demog", list(continuous = "AGE"), s), "needs 'by'")
  ro <- ss_resolve("demog", list(continuous = "AGE", by = "TRT01A"), s)
  expect_identical(ss_an(ro, "CONT")$by, "TRT01A")
  expect_null(tfl_template_params("demog")$by$study)
  # a required treatment argument with no default (a figure's group, km's
  # by) is the report's to write: the study's treatment does not fill it,
  # and not written it stops (canon 1.14, 1.15)
  for (nm in c("forest_hr", "mean_se", "mean_ci")) {
    expect_null(tfl_template_params(nm)$group$study, info = nm)
  }
  expect_null(tfl_template_params("km")$by$study)
  fig <- function(name, args) tfl_resolve_output(tfl_set_report_set(tfl_output("F-9", "figure",
                                                            template = c(list(name = name), args)), "SAF"), s)
  expect_error(fig("forest_hr", list(param = "PFS", population = "SAF")), "needs 'group'")
  expect_error(fig("km", list(param = "PFS")), "needs 'by'")
  # (a table template's `by` with a default: the study's treatment, as before)
  expect_identical(ss_an(ss_resolve("hierarchical", ae_soc_args(), ss_study("TRT01P")), "AE")$by, "TRT01P")
})

test_that("tfl_test_templates(): the analysis set or the treatment with no study source", {
  expect_false(any(grepl("no study source", tfl_test_templates()$status)))
  d <- .tpl_get("summary", "test")
  p <- c(d$params, list(tfl_param("arm", "ARM", type = "vars", study = NULL)))
  suppressMessages(tfl_template("ss_arm", "table", "summary", params = p, body = d$body,
                                example = list(population = "SAF")))
  on.exit(rm("ss_arm", envir = .tpl_registry))
  r <- tfl_test_templates("ss_arm")
  expect_identical(r$status[r$param %in% "arm"], "no study source (population / treatment)")
  # (summary's `by` reads no study value: canon 1.14)
  expect_null(tfl_template_params("ss_arm")$by$study)
})
