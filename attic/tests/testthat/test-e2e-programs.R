# Moved out of tests/testthat/test-e2e-programs.R (attic).

test_that("param_change writes the same step for PARAMCD and AVISIT", {
  x <- tfl_template_expand("param_change", list(population = "SAF", data = "ADVS", by = "TRT01A"))
  dv <- as.character(x$ard$analysis_data[[2L]]$derive)
  # (the ARD's by is the code, PARAMCD; its text is plan_labels()', canon 1.42)
  expect_match(dv, "PARAMCD = reorder_by(PARAMCD, PARAMN)", fixed = TRUE)
  expect_match(dv, "AVISIT = reorder_by(AVISIT, AVISITN)", fixed = TRUE)
})

test_that("lab_abnormal on a data without PARAMN: the parameters in their own order, a message", {
  ep_skip()
  expect_false("PARAMN" %in% names(adlb))
  d <- ep_study(withr::local_tempdir(), c("adsl", "adlb"))
  f <- file.path(d, "spec", "outputs", "T-LA.yml")
  tfl_write_output(tfl_set_report_set(tfl_output("T-LA", "table",
                              template = list(name = "lab_abnormal",
                                              levels = c("LOW", "HIGH"))), "SAF"), f)
  r <- ep_run_child(d, "T-LA")
  expect_true(any(grepl("PARAM = reorder_by(PARAM, PARAMN)", r$code, fixed = TRUE)))
  expect_false(is.null(r$ard), info = paste(r$out, collapse = "\n"))
  expect_true(any(grepl("reorder_by(): the data has no PARAMN", r$out, fixed = TRUE)))
  expect_true(any(r$ard$analysis_id == "ABNORMAL"))
  # the parameters as factor levels, in their own order
  pm <- unique(unlist(r$ard$group2_level[r$ard$group2 %in% "PARAM"]))
  expect_true(length(pm) >= 2L)
  # the same in this R: tfl_build_ard() with the message
  st <- tfl_read_study_spec(d)
  expect_message(a <- tfl_build_ard(st, output_id = "T-LA", dir = d, save = FALSE),
                 "reorder_by\\(\\): the data has no PARAMN")
  expect_identical(nrow(a), nrow(r$ard))
})

test_that("ancova: the differences by emmeans' trt.vs.ctrl, adjusted as `adjust` says", {
  ep_skip()
  skip_if_not_installed("cardx")
  skip_if_not_installed("emmeans")
  d <- ep_study(withr::local_tempdir(), c("adsl", "advs"))
  f <- file.path(d, "spec", "outputs", "T-AN.yml")
  tfl_write_output(tfl_set_report_set(tfl_output("T-AN", "table",
                              template = list(name = "ancova", param = "SYSBP", visit = "CYCLE 2 DAY 1", data = "ADVS")), "SAF"), f)
  r <- ep_run_child(d, "T-AN")
  expect_true(any(grepl("method = \"trt.vs.ctrl\"", r$code, fixed = TRUE)))
  expect_true(any(grepl("adjust = \"none\"", r$code, fixed = TRUE)))
  expect_false(is.null(r$ard), info = paste(r$out, collapse = "\n"))
  expect_false(any(grepl("non-character", r$out)))
  expect_true(any(r$ard$analysis_id == "LSDIFF"))
  expect_true(any(r$ard$variable == "DIFF"))
})
