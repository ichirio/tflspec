# tflspec_v1/tflspec_by_visit: a BDS summary by parameter and visit, the
# columns each group's value and change from baseline, a page a parameter
# (canon 11-18 V1-V6, 12-11).  The package's sample data (fictional) only;
# the study: helper-tpl-bds.R.

bv_report <- function(id, tpl) {
  c(paste0("id: ", id), "kind: table", "label: Vital signs by visit",
    "template:", "  name: tflspec_v1/tflspec_by_visit", tpl)
}

bv_tpl <- c("  population: SAF", "  from: ADVS", "  param: [SYSBP, WEIGHT]", "  by: [TRT01A]")

bv_resolve <- function(tpl) {
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f))
  writeLines(bv_report("T-1", tpl), f)
  tfl_template_resolve(.series_read_yaml(f), study = list(settings = list()))
}

test_that("tflspec_by_visit resolves: its rows, its items, its cards", {
  o <- bv_resolve(bv_tpl)
  r <- stats::setNames(o$ard$analysis_data, vapply(o$ard$analysis_data, `[[`, "", "id"))
  expect_identical(r$adsl_sub$population, "SAF")
  expect_identical(r$rec_sub$from, "ADVS")
  expect_identical(as.character(r$rec_sub$where), "PARAMCD %in% c(\"SYSBP\", \"WEIGHT\")")
  ids <- vapply(o$ard$analyses, `[[`, "", "id")
  expect_identical(ids, c("BIGN", "VALUE", "CHANGE"))
  # the where param after the parameters
  o2 <- bv_resolve(c(bv_tpl, "  where: !r ANL01FL == \"Y\""))
  r2 <- stats::setNames(o2$ard$analysis_data, vapply(o2$ard$analysis_data, `[[`, "", "id"))
  expect_identical(as.character(r2$rec_sub$where),
                   "PARAMCD %in% c(\"SYSBP\", \"WEIGHT\") & (ANL01FL == \"Y\")")
})

test_that("tflspec_by_visit: population, from, param and by are required (canon 12-11)", {
  for (p in c("population", "from", "param", "by")) {
    tpl <- bv_tpl[!startsWith(bv_tpl, paste0("  ", p, ":"))]
    expect_error(bv_resolve(tpl), p, info = p)
  }
})

test_that("tflspec_by_visit on two arms: the ARD as dplyr's, the baseline's change empty, a page a parameter", {
  bds_skip()
  d <- bds_study(withr::local_tempdir())
  r <- bds_run(d, "T-1", bv_report("T-1", bv_tpl))
  # an analysis a parameter (its code), BIGN first
  expect_identical(unique(r$ard$analysis_id), c("BIGN", "SYSBP", "WEIGHT"))
  h <- bds_helpers()
  for (v in c("AVAL", "CHG")) {
    got <- h$ard_stats(r$ard, "SYSBP", variable = v, stats = c("N", "mean", "mean_lcl"),
                       by = c("TRT01A", "AVISIT"))
    want <- bds_direct("SYSBP", v)
    got <- got[order(got$TRT01A, got$AVISIT), ]
    want <- want[order(want$TRT01A, want$AVISIT), ]
    expect_identical(as.integer(got$N), want$N, info = v)
    expect_equal(got$mean, want$mean, info = v)
    expect_equal(got$mean_lcl, want$mean_lcl, info = v)
  }
  # the change at baseline: no row (its cells empty)
  chg <- h$ard_stats(r$ard, "SYSBP", variable = "CHG", stats = "N", by = c("TRT01A", "AVISIT"))
  expect_false("BASELINE" %in% chg$AVISIT)
  txt <- readLines(r$rtf, warn = FALSE)
  expect_true(any(grepl("Parameter: SYSBP", txt, fixed = TRUE)))
  expect_true(any(grepl("Parameter: WEIGHT", txt, fixed = TRUE)))
  for (s in c("Drug X (N=80)", "Control (N=78)", "Change from Baseline", "BASELINE", "CYCLE 3 DAY 1")) {
    expect_true(any(grepl(s, txt, fixed = TRUE)), info = s)
  }
})

test_that("tflspec_by_visit on one arm, and its Total column", {
  bds_skip()
  d <- bds_study(withr::local_tempdir(), one_arm = TRUE)
  r <- bds_run(d, "T-1", bv_report("T-1", bv_tpl))
  h <- bds_helpers()
  got <- h$ard_stats(r$ard, "WEIGHT", variable = "CHG", stats = "N", by = c("TRT01A", "AVISIT"))
  want <- bds_direct("WEIGHT", "CHG", one_arm = TRUE)
  expect_identical(unique(got$TRT01A), "Drug X")
  expect_identical(as.integer(got$N[order(got$AVISIT)]), want$N[order(want$AVISIT)])
  txt <- readLines(r$rtf, warn = FALSE)
  expect_true(any(grepl("Drug X (N=80)", txt, fixed = TRUE)))
  expect_false(any(grepl("Control", txt, fixed = TRUE)))
  # total: the overall rows, a Total column
  d2 <- bds_study(withr::local_tempdir())
  r2 <- bds_run(d2, "T-2", bv_report("T-2", c(bv_tpl, "  total: true")))
  txt2 <- readLines(r2$rtf, warn = FALSE)
  expect_true(any(grepl("Total", txt2, fixed = TRUE)))
})
